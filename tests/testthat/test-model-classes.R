# Every kind of model through every table (TEST-8). The models are in
# helper-models.R, and the checks in helper-model-checks.R. To see the problems
# of one class: devtools::load_all(); model_problems(model_examples$lm)

# What is expected of some examples, as patterns of the problems
known_problems <- list(
  # apa_performance() stops, because these models have no fit statistics
  glmrob = "^performance: error: Robust GLMs .* have no fit statistics",
  weightit = "^performance: error: Models fit with WeightIt .* have no fit statistics",
  `mira-glm` = "^performance: error: mice pools no fit statistics",
  # apa_text() does not support Bayesian models yet
  stanreg = "RET-3: no values for apa_text\\(\\)$"
)

# Classes that apa_parameters() takes without an example here
without_example <- c(
  # Tables of terms, not of coefficients
  "aov", "aovlist", "afex_aov", "manova", "mixed",
  # Lists of them are not supported, or they are not single models
  "lavaan", "mediate", "medsens", "mipo", "rqs", "fixest_multi", "censReg", "vglm",
  # They share the code of a class with an example, and have their own tests
  "coxph.penal", "ordinal_weightit", "multinom_weightit", "coxph_weightit", "psm", "orm",
  "svrepglm", "svrepcoxph",
  # Compiling the models is slow (stanreg models are of the same kind)
  "brmsfit"
)

test_that("every class that apa_parameters() takes has an example", {
  with_example <- unname(vapply(model_examples, \(e) e$class, ""))
  registered <- unname(unlist(get("checked_model_classes", asNamespace("apa7"))$apa_parameters))
  expect_setequal(c(with_example, without_example), registered)
  expect_length(intersect(with_example, without_example), 0)
  # (lme4 models are listed by their first class, which is not that of the kind)
  kinds <- unlist(lapply(get("model_kinds", asNamespace("apa7")), \(kind) kind$classes), use.names = FALSE)
  expect_setequal(setdiff(kinds, registered), c("merMod", "rma"))
  expect_false(anyDuplicated(names(model_examples)) > 0)
  expect_true(all(names(known_problems) %in% names(model_examples)))
})

test_that("the checks find problems", {
  tbl <- apa_parameters(lm(mpg ~ wt, mtcars))
  expect_length(c(table_problems(tbl), note_problems(tbl), text_problems(tbl)), 0)
  bad <- tbl
  bad[[2]][1] <- "NA"
  bad[[3]][1] <- "-0.12"
  colnames(bad)[4] <- "t_value"
  bad[[5]] <- ""
  expect_match(table_problems(bad), "cells with NA|FMT-2|TAB-1|without values")
  expect_length(table_problems(bad), 4)
  expect_match(table_problems(as.data.frame(tbl)), "RET-1")
  # Stars and definitions
  starred <- apa_parameters(lm(mpg ~ wt, mtcars), starred = "Coefficient")
  expect_length(note_problems(starred), 0)
  unstarred <- starred
  unstarred[] <- lapply(tbl, identity)
  expect_match(note_problems(unstarred), "stars the table does not have")
  unexplained <- starred
  attr(unexplained, "apa_note") <- attr(tbl, "apa_note")
  expect_match(note_problems(unexplained), "stars that the note does not explain")
  attr(starred, "apa_note") <- NULL
  expect_match(note_problems(starred), "RET-2")
  attr(starred, "apa7_text") <- NULL
  expect_match(text_problems(starred), "RET-3")
})

# (APA7_MODEL_EXAMPLES is a regular expression of the examples to run)
for (example in model_examples[grepl(Sys.getenv("APA7_MODEL_EXAMPLES", "."), names(model_examples))]) {
  test_that(paste("every table is complete:", example$name), {
    skip_on_cran()
    for (pkg in example$pkgs) skip_if_not_installed(pkg)
    problems <- model_problems(example)
    known <- known_problems[[example$name]]
    if (!is.null(known)) {
      # (If this fails, the exception is no longer needed)
      expect_true(any(grepl(known, problems)), label = paste("the known problem of", example$name))
      problems <- problems[!grepl(known, problems)]
    }
    expect_identical(problems, character(0))
  })
}
