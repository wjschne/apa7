test_that("apa_supported_models() returns a tibble with one row per class and function", {
  m <- apa_supported_models()
  expect_s3_class(m, "tbl_df")
  expect_named(m, c("class", "apa_function", "method", "supported", "note"))
  expect_type(m$supported, "logical")
  expect_false(anyNA(m$supported))
  expect_false(anyDuplicated(m[c("class", "apa_function")]) > 0)
})

test_that("apa_supported_models() lists every registered class (TAB-9)", {
  skip_on_cran()
  m <- apa_supported_models()
  for (generic in names(checked_model_classes)) {
    for (method in names(checked_model_classes[[generic]])) {
      for (cls in checked_model_classes[[generic]][[method]]) {
        row <- m[m$class == cls & m$apa_function == generic, ]
        expect_equal(nrow(row), 1, label = paste(generic, cls))
        expect_equal(row$method, method, label = paste(generic, cls))
      }
    }
  }
})

test_that("apa_supported_models() names exported functions and existing methods", {
  m <- apa_supported_models()
  expect_true(all(m$apa_function %in% getNamespaceExports("apa7")))
  with_method <- m[!is.na(m$method), ]
  for (i in seq_len(nrow(with_method))) {
    expect_false(
      is.null(utils::getS3method(with_method$apa_function[i], with_method$method[i], optional = TRUE)),
      label = paste(with_method$apa_function[i], with_method$method[i])
    )
  }
})

test_that("limits name registered classes", {
  for (generic in names(model_class_limits)) {
    registered <- unlist(checked_model_classes[[generic]], use.names = FALSE)
    expect_true(all(names(model_class_limits[[generic]]) %in% registered), label = generic)
  }
})

test_that("apa_supported_models() marks classes that stop with an error", {
  m <- apa_supported_models()
  row <- function(cls, f) m[m$class == cls & m$apa_function == f, ]
  expect_false(row("glm", "apa_anova")$supported)
  expect_match(row("glm", "apa_anova")$note, "^Generalized linear models")
  expect_true(row("glm", "apa_parameters")$supported)
  expect_false(row("clogit", "apa_parameters")$supported)
  expect_match(row("clogit", "apa_parameters")$note, "odds ratios")
  # cli markup is turned into plain text
  expect_no_match(row("clogit", "apa_parameters")$note, "{", fixed = TRUE)
  expect_true(row("vglm", "apa_parameters")$supported)
  expect_match(row("vglm", "apa_parameters")$note, "tobit")

  # The rows agree with what the functions do
  fit_glm <- glm(am ~ wt, family = binomial, data = mtcars)
  expect_error(apa_anova(fit_glm), "F")
  expect_s3_class(apa_parameters(fit_glm), "apa7_tbl")
})

test_that("apa_supported_models() lists inputs that are not models", {
  m <- apa_supported_models()
  others <- m[is.na(m$method), ]
  expect_true(all(c("htest", "fa", "estimate_means", "n_factors") %in% others$class))
  expect_true(all(others$supported[others$class != "clogit"]))
  expect_match(m$note[m$class == "fa" & m$apa_function == "apa_factor_cor"], "correlated")
})

test_that("the checklist of models in dev/priorities.md agrees with apa_supported_models()", {
  path <- test_path("../../dev/priorities.md")
  skip_if_not(file.exists(path), "dev/priorities.md is not in the built package")
  lines <- readLines(path, encoding = "UTF-8")
  start <- grep("^## Models supported by parameters", lines)
  end <- grep("^## ", lines)
  end <- end[end > start][1]
  items <- regmatches(lines[start:end], regexec("^- \\[([ x])\\] `([^`]+)`", lines[start:end]))
  items <- items[lengths(items) == 3]
  listed <- vapply(items, `[`, "", 3)
  checked <- vapply(items, `[`, "", 2) == "x"

  m <- apa_supported_models()
  supported <- m[m$supported, ]
  # A checked class is supported, or is the class of a method (e.g., merMod)
  known <- c(supported$class, supported$method)
  expect_equal(setdiff(listed[checked], known), character(0))
  # An unchecked class that is supported has a limit (e.g., vglm)
  unchecked <- intersect(listed[!checked], supported$class)
  limited <- unique(supported$class[!is.na(supported$note) & !is.na(supported$method)])
  expect_equal(setdiff(unchecked, limited), character(0))
})
