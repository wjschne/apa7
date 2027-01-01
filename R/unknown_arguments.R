# Warnings about unknown arguments ----

#' Warn about arguments in `...` that nothing uses
#'
#' Arguments in `...` go on to other functions, many of which ignore what they
#' do not know, so a misspelled argument would leave no trace. An argument is
#' known if apa7, or a package that apa7 passes arguments to, has an argument
#' with its name for any kind of model. (So `exponentiate` is known for every
#' model, although it does nothing for some.)
#'
#' Nothing is checked in calls that apa7 itself makes, because the user's own
#' call was checked.
#' @param given names of the arguments in `...` (from `...names()`)
#' @param fun name of the function that the user called
#' @param frame number of that function's frame
#' @keywords internal
#' @noRd
check_unknown_arguments <- function(given, fun, frame = sys.parent(), call = rlang::caller_env()) {
  given <- unique(given[!is.na(given) & nzchar(given)])
  if (length(given) == 0 || is_internal_call(frame)) {
    return(invisible(character(0)))
  }
  unknown <- setdiff(given, known_arguments(fun))
  if (length(unknown) > 0) {
    cli::cli_warn(
      c(
        "{.fn {fun}} has no argument{?s} {.or {.arg {unknown}}}, so {cli::qty(unknown)}{?it was/they were} ignored.",
        argument_hints(unknown, own_arguments(fun), known_arguments(fun))
      ),
      class = "apa7_unknown_argument",
      call = call
    )
  }
  invisible(unknown)
}

#' Does another package have the method for an object?
#'
#' apa7 cannot know which arguments such a method uses, so they are not
#' checked. An argument that the method does not have is an error, unless the
#' method has `...`.
#' @param x object that a generic of apa7 dispatches on
#' @param generic name of the generic
#' @param envir where the generic was called
#' @returns `TRUE` or `FALSE`
#' @keywords internal
#' @noRd
has_outside_method <- function(x, generic, envir = rlang::caller_env(2)) {
  for (cls in c(.class2(x), "default")) {
    method <- utils::getS3method(generic, cls, optional = TRUE, envir = envir)
    if (!is.null(method)) {
      return(!identical(topenv(environment(method)), topenv()))
    }
  }
  FALSE # nocov
}

#' Was a function called by another apa7 function?
#'
#' Follows the callers rather than the call stack, because with a pipe
#' (`apa_parameters(fit) |> apa_flextable()`) the first function runs while
#' the second is on the stack.
#' @param frame number of the function's frame
#' @keywords internal
#' @noRd
is_internal_call <- function(frame) {
  ns <- topenv()
  parents <- sys.parents()
  while (frame > 0) {
    parent <- parents[frame]
    if (parent <= 0 || parent >= frame) {
      return(FALSE)
    }
    if (identical(environment(sys.function(parent)), ns)) {
      return(TRUE)
    }
    frame <- parent
  }
  FALSE
}

#' Arguments of a table function and its methods
#' @keywords internal
#' @noRd
own_arguments <- function(fun) {
  setdiff(function_arguments("apa7", paste0("^", fun, "($|\\.)")), c("...", "fit"))
}

#' Arguments that a table function, or a function it passes `...` to, has
#'
#' Found once per session for each function.
#' @keywords internal
#' @noRd
known_arguments <- function(fun) {
  if (is.null(the$known_arguments[[fun]])) {
    the$known_arguments[[fun]] <- setdiff(
      c(own_arguments(fun), passed_arguments(fun)),
      # emmeans has `adjust`, but apa7 and modelbased use `p_adjust`. `digits`
      # of other packages is for what they print, which apa7 formats.
      if (fun %in% c("apa_means", "apa_contrasts", "apa_slopes")) c("adjust", "digits")
    )
  }
  the$known_arguments[[fun]]
}

#' Arguments of the functions of other packages that `...` goes to
#' @keywords internal
#' @noRd
passed_arguments <- function(fun) {
  parameters <- \() {
    c(
      function_arguments("parameters", "^(model_parameters|standard_error|p_value|ci)($|\\.)"),
      function_arguments("bayestestR", "^describe_posterior($|\\.)"),
      # Standard errors of quantile regressions
      function_arguments("quantreg", "^(summary\\.rqs?|boot\\.rq)$")
    )
  }
  switch(
    fun,
    # (ANOVA models get an apa_anova() table, and lists of models the tests of
    # apa_performance_comparison())
    apa_parameters = c(
      parameters(),
      own_arguments("apa_anova"),
      own_arguments("apa_performance_comparison")
    ),
    apa_anova = parameters(),
    # (psych::corTest() was used before 0.3.0)
    apa_cor = c(
      function_arguments("correlation", "^(correlation|cor_test)$"),
      function_arguments("stats", "^cor\\.test($|\\.)"),
      "adjust", "use", "x", "y"
    ),
    apa_collinearity = function_arguments("performance", "^check_collinearity($|\\.)"),
    apa_htest = c(
      function_arguments(
        "stats",
        "^(t|wilcox|cor|chisq|fisher|mcnemar|kruskal|oneway|friedman)\\.test($|\\.)"
      ),
      function_arguments("WRS2", "^(yuen|yuend|t1way|rmanova)$")
    ),
    apa_means = ,
    apa_contrasts = ,
    apa_slopes = c(
      function_arguments("modelbased", "^(estimate_(means|contrasts|slopes)|get_(margin|em))"),
      function_arguments("insight", "^get_datagrid($|\\.)"),
      function_arguments("marginaleffects", "^(avg_)?(predictions|comparisons|slopes)$"),
      function_arguments("emmeans", "^(emmeans|emtrends|ref_grid|contrast\\.emmGrid|summary\\.emmGrid)$")
    )
  )
}

#' Arguments of the functions of a package whose names match a pattern
#' @returns character vector, empty if the package is not installed
#' @keywords internal
#' @noRd
function_arguments <- function(package, pattern) {
  if (!requireNamespace(package, quietly = TRUE)) {
    return(character(0))
  }
  ns <- asNamespace(package)
  functions <- mget(ls(ns, pattern = pattern), envir = ns, mode = "function", ifnotfound = list(NULL))
  arguments <- unlist(lapply(functions, \(f) names(formals(f))), use.names = FALSE)
  setdiff(unique(arguments), "...")
}

#' Stop if something in `...` of apa_performance_comparison() is not a model
#'
#' Everything in `...` is taken as a model, so a misspelled argument (e.g.,
#' `metric = "R2"`) would be compared with the models.
#' @param dots list of what was given in `...`
#' @keywords internal
#' @noRd
check_comparison_arguments <- function(dots, call = rlang::caller_env()) {
  not_models <- names(dots)[purrr::map_lgl(dots, is.atomic)]
  not_models <- not_models[nzchar(not_models)]
  if (length(not_models) > 0) {
    cli::cli_abort(
      c(
        "{.fn apa_performance_comparison} has no argument{?s} {.or {.arg {not_models}}}.",
        argument_hints(not_models, own_arguments("apa_performance_comparison"))
      ),
      call = call
    )
  }
}

# Warnings about unknown columns ----

#' Warn about names of columns, or fit statistics, that do not exist
#'
#' Columns that a model does not have are left out without a warning, because
#' one set of columns can be used for several kinds of models. A name that no
#' table has is likely to be misspelled.
#' @param ... the arguments to check, named (e.g., `metrics = metrics`)
#' @param column_formats formats given by the user, whose columns are known
#' @keywords internal
#' @noRd
check_unknown_columns <- function(..., column_formats = NULL, frame = sys.parent(), call = rlang::caller_env()) {
  if (is_internal_call(frame)) {
    return(invisible(character(0)))
  }
  given <- list(...)
  known <- c(
    names(S7::S7_data(the$column_formats)),
    names(column_formats),
    lavaan_fit_metrics,
    lavaan_change_metrics,
    other_column_names
  )
  for (argument in names(given)) {
    columns <- given[[argument]]
    if (!is.character(columns)) {
      next
    }
    unknown <- setdiff(columns, c(known, NA, ""))
    # B and beta are formats of columns that tables of coefficients do not have
    if ("predictor_parameters" %in% names(given)) {
      unknown <- union(unknown, setdiff(intersect(columns, c("B", "b", "beta")), names(column_formats)))
    }
    what <- if (argument %in% c("metrics", "performance_parameters")) "fit statistic" else "column"
    if (length(unknown) > 0) {
      cli::cli_warn(
        c(
          "There is no {what} named {.or {.val {unknown}}} (in {.arg {argument}}), so {cli::qty(unknown)}{?it was/they were} ignored.",
          column_hints(unknown, known),
          i = "The names are in {.help [{.fn column_formats}](apa7::column_formats)}."
        ),
        class = "apa7_unknown_column",
        call = call
      )
    }
  }
  invisible(NULL)
}

#' Warn that a table of coefficients has none of the columns asked for
#'
#' The names are known, but the model does not have them. (Names that no table
#' has get the warning of `check_unknown_columns()`.)
#' @keywords internal
#' @noRd
warn_no_columns <- function(predictor_parameters) {
  asked <- intersect(
    setdiff(predictor_parameters, c("Parameter", "B", "b", "beta")),
    names(S7::S7_data(the$column_formats))
  )
  if (length(asked) > 0) {
    cli::cli_warn(
      c(
        "The table has no {.or {.val {asked}}}, so it shows only the names of the rows.",
        i = "Choose other columns in {.arg predictor_parameters}."
      ),
      class = "apa7_no_columns",
      call = NULL
    )
  }
  invisible(NULL)
}

#' Names of columns and fit statistics that have no column format of their own
#' @keywords internal
#' @noRd
other_column_names <- c(
  "all", "common",
  # apa_anova()
  "Effect_Size", "Statistic",
  # Meta-analyses
  "k", "QE", "p_QE", "QM", "p_QM", "tau2", "tau2_CI", "sigma2", "I2", "I2_CI", "H2"
)

# Suggestions ----

#' "Did you mean" hints for unknown arguments
#' @param own arguments of the apa7 function, which are suggested first
#' @param known every argument that it can take
#' @keywords internal
#' @noRd
argument_hints <- function(unknown, own, known = own) {
  hints <- purrr::map_chr(unknown, \(x) {
    if (x %in% c("digits", "accuracy", "decimals")) {
      return("Set the number of decimals with {.code apa7_defaults(accuracy = .001)}.")
    }
    if (x == "note") {
      return("Add the note with {.code apa_flextable(note = TRUE)}.")
    }
    similar <- if (x == "adjust") "p_adjust" else similar_name(x, own)
    if (is.na(similar)) {
      similar <- similar_name(x, known)
    }
    if (is.na(similar)) {
      return(NA_character_)
    }
    paste0("Did you mean {.arg ", similar, "}?")
  })
  hints <- unique(hints[!is.na(hints)])
  stats::setNames(hints, rep("i", length(hints)))
}

#' "Did you mean" hints for unknown columns
#' @keywords internal
#' @noRd
column_hints <- function(unknown, known) {
  similar <- purrr::map_chr(unknown, \(x) {
    switch(
      tolower(x),
      b = "Coefficient",
      beta = "Std_Coefficient",
      similar_name(x, setdiff(known, c("B", "b", "beta")))
    )
  })
  similar <- unique(similar[!is.na(similar)])
  if (length(similar) == 0) {
    return(NULL)
  }
  c(i = paste0("Did you mean ", paste0("{.val ", similar, "}", collapse = " and "), "?"))
}

#' The known name that is most like an unknown one
#'
#' Names are alike if they differ by a few letters, start with the same four
#' letters, or one is a whole word of the other (e.g., `predictor_labels` and
#' `labels`).
#' @returns string, or `NA` if none is alike
#' @keywords internal
#' @noRd
similar_name <- function(x, known) {
  known <- unique(known)
  distance <- drop(utils::adist(x, known, ignore.case = TRUE))
  words <- strsplit(tolower(x), "[_.]")[[1]]
  close <- distance <= max(1, floor(nchar(x) / 4))
  same_start <- nchar(x) >= 4 & nchar(known) >= 4 &
    tolower(substring(known, 1, 4)) == tolower(substring(x, 1, 4))
  same_word <- nchar(known) >= 4 & tolower(known) %in% words
  if (!any(close | same_start | same_word)) {
    return(NA_character_)
  }
  # The closest spelling first, then a shared word, then a shared start
  rank <- ifelse(close, 0, ifelse(same_word, 100, ifelse(same_start, 200, Inf))) + distance
  known[which.min(rank)]
}
