# Checks of the rules in dev/CONVENTIONS.md marked "Checked". Rule IDs refer
# to that file. Known departures are listed with the number of their row in
# its "Open inconsistencies" table, and should be removed here when fixed.

ns <- asNamespace("apa7")
exported <- sort(getNamespaceExports("apa7"))
exported <- exported[vapply(exported, \(f) is.function(get(f, ns)), logical(1))]

table_generics <- c(
  "apa_agreement", "apa_anova", "apa_balance", "apa_chisq", "apa_collinearity",
  "apa_contrasts", "apa_cor",
  "apa_descriptives", "apa_factor_cor", "apa_htest", "apa_loadings",
  "apa_means", "apa_n_factors", "apa_parameters", "apa_performance",
  "apa_performance_comparison", "apa_publication_bias", "apa_reliability",
  "apa_slopes", "apa_subgroups"
)
# Table functions and their S3 methods
table_functions <- ls(ns, all.names = TRUE)
table_functions <- table_functions[
  table_functions %in% table_generics |
    sub("[.].*$", "", table_functions) %in% table_generics &
      grepl(".", table_functions, fixed = TRUE)
]

# Deprecated arguments of each function (ARG-7)
deprecated <- list(
  apa_cor = c(
    "output", "note", "font_family", "font_size", "text_color", "border_color",
    "border_width", "line_spacing", "table_width", "p_value"
  ),
  apa_p_star_note = "x",
  add_break_columns = "d",
  column_formats = c("variable_labels", "intercept_text", "starred_columns")
)

arg_names <- function(f) names(formals(get(f, ns)))
after_dots <- function(f) {
  a <- arg_names(f)
  i <- match("...", a)
  if (is.na(i)) character(0) else a[-seq_len(i)]
}

# Help pages from the source package when it is available (devtools::test()),
# otherwise from the installed package (R CMD check)
pkg_root <- normalizePath(file.path(testthat::test_path(), "..", ".."), mustWork = FALSE)
rd_db <- if (file.exists(file.path(pkg_root, "DESCRIPTION")) && dir.exists(file.path(pkg_root, "man"))) {
  tools::Rd_db(dir = pkg_root)
} else {
  tools::Rd_db("apa7")
}
rd_aliases <- lapply(rd_db, \(rd) {
  unlist(lapply(rd[vapply(rd, attr, "", "Rd_tag") == "\\alias"], as.character))
})
rd_for <- function(f) {
  rd_db[[which(vapply(rd_aliases, \(a) f %in% a, logical(1)))[1]]]
}
rd_section <- function(rd, tag) {
  parts <- rd[vapply(rd, attr, "", "Rd_tag") == tag]
  paste(unlist(lapply(parts, \(p) paste(unlist(p), collapse = ""))), collapse = " ")
}

test_that("ARG-1: the first argument of a table function is fit or data", {
  skip_on_cran()
  for (f in table_functions) {
    expect_true(arg_names(f)[1] %in% c("fit", "data", "..."), label = f)
  }
})

test_that("ARG-2: renamed argument names are not used for new arguments", {
  # Old names that 0.3.0 replaced. They may remain only as deprecated
  # arguments (ARG-7).
  retired <- c("p_value", "d", "variable_labels", "categorical_test")
  for (f in exported) {
    current <- setdiff(arg_names(f), c(after_dots(f), deprecated[[f]]))
    expect_false(any(retired %in% current), label = f)
  }
})

test_that("ARG-2: shared arguments have the shared defaults", {
  skip_on_cran()
  default_of <- function(f, a) formals(get(f, ns))[[a]]
  for (f in c(exported, table_functions)) {
    a <- arg_names(f)
    if ("alpha" %in% a && f != "apa_p_star_note") {
      expect_equal(eval(default_of(f, "alpha")), c(.05, .01, .001), label = paste(f, "alpha"))
    }
    if ("ci" %in% a && f != "apa7_defaults") {
      expect_identical(default_of(f, "ci"), quote(getOption("apa7.ci", .95)), label = paste(f, "ci"))
    }
    if ("digits" %in% a && f != "sci_md") {
      expect_equal(default_of(f, "digits"), 2, label = paste(f, "digits"))
    }
    for (sel in intersect(c("starred", "bolded"), a)) {
      d <- eval(default_of(f, sel))
      expect_true(identical(d, NA) || is.character(d), label = paste(f, sel))
    }
    # Deprecated arguments after `...` (ARG-7) have no default
    for (setting in setdiff(intersect(c("column_formats", "table_width", "accuracy"), a), after_dots(f))) {
      expect_null(default_of(f, setting), label = paste(f, setting))
    }
  }
})

test_that("ARG-3: no function takes both digits and accuracy", {
  for (f in exported) {
    expect_false(all(c("digits", "accuracy") %in% arg_names(f)), label = f)
  }
})

test_that("ARG-7: deprecated arguments come after the current ones", {
  for (f in names(deprecated)) {
    a <- arg_names(f)
    # After `...`, or last when the function has no `...`
    old <- deprecated[[f]]
    ok <- if ("..." %in% a) all(old %in% after_dots(f)) else setequal(utils::tail(a, length(old)), old)
    expect_true(ok, label = f)
  }
})

test_that("ARG-8: argument names are snake_case", {
  skip_on_cran()
  exceptions <- c("...", ".before", ".data", "launch.browser", "NA_value")
  for (f in c(exported, table_functions)) {
    a <- setdiff(arg_names(f), exceptions)
    expect_true(all(grepl("^[a-z][a-z0-9_]*$", a)), label = paste(f, paste(a, collapse = ", ")))
  }
})

test_that("RET-1: table functions document an apa7_tbl return value", {
  for (f in table_generics) {
    expect_match(rd_section(rd_for(f), "\\value"), "apa7_tbl", label = f)
  }
})

test_that("RET-1: the apa7_tbl help page names every table function", {
  description <- rd_section(rd_for("apa7_tbl"), "\\description")
  for (f in table_generics) {
    expect_match(description, f, fixed = TRUE, label = f)
  }
})

test_that("RET-1: regression tables are apa7_tbl objects", {
  fit1 <- lm(mpg ~ wt, data = mtcars)
  fit2 <- lm(mpg ~ wt + hp, data = mtcars)
  expect_s3_class(apa_parameters(fit1), "apa7_tbl")
  expect_s3_class(apa_performance(fit1), "apa7_tbl")
  expect_s3_class(apa_performance_comparison(fit1, fit2), "apa7_tbl")
})

test_that("DOC-3: every exported function has examples", {
  for (f in exported) {
    expect_true(nzchar(rd_section(rd_for(f), "\\examples")), label = f)
  }
})

test_that("DOC-4: help pages have no characters that the PDF manual cannot print", {
  for (f in exported) {
    text <- paste(as.character(rd_for(f)), collapse = "")
    # Greek letters, arrows, and math symbols
    expect_no_match(text, "[\u0370-\u03ff\u2190-\u22ff]", label = f)
  }
})

test_that("DOC-5: every method cited in a note is in a help page's references", {
  skip_on_cran()
  bib <- readLines(system.file("apa7.bib", package = "apa7"), encoding = "UTF-8")
  # Citation keys in the package code (strings passed to cite())
  code <- unlist(lapply(ls(ns, all.names = TRUE), \(f) {
    obj <- get(f, ns)
    if (is.function(obj)) deparse(obj) else character(0)
  }))
  keys <- unique(unlist(regmatches(code, gregexpr("\"[a-z]+[A-Z][A-Za-z]+[0-9]{4}\"", code))))
  keys <- gsub("\"", "", keys)
  keys <- keys[keys %in% sub("^@[a-z]+\\{([^,]+),.*$", "\\1", bib)]
  expect_gt(length(keys), 0)
  references <- paste(vapply(rd_db, rd_section, "", "\\references"), collapse = " ")
  # Keys are written without accents (e.g., burkner for Buerkner with an umlaut)
  references <- chartr(
    "àáâäãåèéêëìíîïòóôöõùúûüýñç",
    "aaaaaaeeeeiiiiooooouuuuync",
    references
  )
  # Keys join surname particles (e.g., vanbuuren for van Buuren)
  references <- gsub(
    "(?i)\\b(van|von|de|der|den|du|la|le) (?=[A-Za-z])",
    "\\1",
    references,
    perl = TRUE
  )
  for (k in keys) {
    # The key is the first author's surname, a title word, and the year
    surname <- sub("^([a-z]+).*$", "\\1", k)
    year <- sub("^.*([0-9]{4})$", "\\1", k)
    found <- grepl(
      paste0("(?i)\\b", surname, "\\b[^()]*\\(", year, "\\)"),
      references,
      perl = TRUE
    )
    expect_true(found, label = k)
  }
})

test_that("CODE-2: errors, warnings, and messages use cli", {
  skip_on_cran()
  base_call <- "(^|[^A-Za-z0-9_.:])(stop|warning|message)[(]|rlang::(abort|warn|inform)[(]"
  for (f in ls(ns, all.names = TRUE)) {
    obj <- get(f, ns)
    if (!is.function(obj)) next
    code <- deparse(obj)
    expect_false(any(grepl(base_call, code)), label = f)
  }
})

test_that("no function calls one of its own named data(), which R CMD check notes", {
  skip_on_cran()
  own <- vapply(ls(ns, all.names = TRUE), \(f) {
    obj <- get(f, ns)
    is.function(obj) && any(grepl("(^|[^A-Za-z0-9_.:])data[(]", deparse(obj)))
  }, logical(1))
  expect_equal(names(which(own)), character())
})

test_that("CODE-2: conditions raised in helpers name the user's function", {
  skip_on_cran()
  exported <- getNamespaceExports(ns)
  methods <- ls(ns[[".__S3MethodsTable__."]], all.names = TRUE)
  # cli_abort() and cli_warn() calls in a function body
  conditions <- function(e) {
    out <- list()
    walk <- function(x) {
      if (is.call(x)) {
        fn <- x[[1]]
        name <- if (is.call(fn) && identical(fn[[1]], as.name("::"))) {
          as.character(fn[[3]])
        } else if (is.name(fn)) {
          as.character(fn)
        } else {
          ""
        }
        if (name %in% c("cli_abort", "cli_warn")) {
          out[[length(out) + 1]] <<- x
        }
        for (a in as.list(x)[-1]) {
          if (!missing(a)) walk(a)
        }
      }
    }
    walk(e)
    out
  }
  # Exported functions and methods are the user's call already
  for (f in setdiff(ls(ns, all.names = TRUE), c(exported, methods))) {
    obj <- get(f, ns)
    if (!is.function(obj)) next
    for (cnd in conditions(body(obj))) {
      expect_true("call" %in% names(cnd), label = paste(f, deparse1(cnd[[2]])))
    }
  }
})

test_that("CODE-2: helper errors and warnings name the exported function", {
  # Verbose, so the once-in-a-while warning is not used up for other tests
  rlang::local_options(rlib_warning_verbosity = "verbose")
  w <- rlang::catch_cnd(apa_p_star_note(x = 0.05), "warning")
  expect_identical(rlang::call_name(w$call), "apa_p_star_note")
  e <- rlang::catch_cnd(apa_htest(list(t.test(1:10), shapiro.test(c(2, 4, 3, 7, 5)))), "error")
  expect_match(conditionMessage(e), "does not support this test")
  expect_identical(rlang::call_name(e$call), "apa_htest")
  e <- rlang::catch_cnd(
    apa_reliability(data.frame(a = 1:2, b = 2:1, c = 1:2), scales = list(s = c("a", "b", "c"))),
    "error"
  )
  expect_identical(rlang::call_name(e$call), "apa_reliability")
  fit <- lm(mpg ~ wt, data = mtcars)
  class(fit) <- c("my_lm", class(fit))
  w <- rlang::catch_cnd(apa_parameters(fit), "warning")
  expect_identical(rlang::call_name(w$call), "apa_parameters")
})

test_that("TAB-7: every kind of model with default rows is in the apa_parameters() Details", {
  classes <- unique(unlist(lapply(get("model_kinds", ns), \(kind) kind$classes)))
  details <- rd_section(rd_for("apa_parameters"), "\\details")
  # Mixed models are named by package in the table (lme4, glmmTMB, nlme), and
  # robust ones by function
  named_by_package <- c(merMod = "lme4", lme = "nlme", gam = "mgcv", rlmerMod = "rlmer")
  for (cls in classes) {
    name <- if (cls %in% names(named_by_package)) named_by_package[[cls]] else cls
    expect_match(details, name, fixed = TRUE, label = cls)
  }
})

test_that("DOC-1: every argument of an exported function is documented", {
  # (R CMD check warns of this too, but only after a push)
  skip_on_cran()
  root <- testthat::test_path("..", "..")
  skip_if_not(dir.exists(file.path(root, "man")), "The help files are not here")
  problems <- tools::checkDocFiles(dir = normalizePath(root))
  expect_length(problems, 0)
})
