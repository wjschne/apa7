# Before-and-after snapshots of apa7 tables and notes
#
# The tests check chosen values and note phrases, not whole tables, so a
# refactor can change a header, a column order, or a note sentence without
# failing a test. This script renders the cells and note of a fixed set of
# tables and compares two runs. The tables are of each model class alone, in
# lists of models in rows and columns, and in apa_performance_comparison()
# (also with metrics = "all", and with `vcov` and `se` where the class uses
# them); of lists of models of different classes; and of a few other table
# functions.
#
# From the package root:
#
#   Rscript dev/snapshots.R record before      # on the code before a change
#   Rscript dev/snapshots.R record after       # on the code after it
#   Rscript dev/snapshots.R compare before after
#
# `record <label> <pattern>` records only the cases whose names match the
# regular expression. Output goes to dev/snapshots/<label>/ (gitignored), one
# file per case. A case whose package is not installed is recorded as
# skipped, so compare runs made with the same packages installed. Models are
# fit with fixed seeds. brms models are left out because compiling them is
# slow; rstanarm models are of the same kind to apa7.
#
# Each group of cases (a pair of models, or the other tables) runs in an R
# process of its own, so that no case depends on the packages that another
# loaded. They share a copy of apa7 installed in a temporary folder when the
# run starts, which loads faster than the source and is not affected by edits
# made during the run. APA7_SNAPSHOT_WORKERS sets how many run at once (8, or
# half of the cores if that is fewer; more were slower).

args <- commandArgs(trailingOnly = TRUE)
# (`group <label> <pattern> <group>` is how `record` runs one group)
if (length(args) < 2 || !args[[1]] %in% c("record", "compare", "group")) {
  stop(
    "Usage: Rscript dev/snapshots.R record <label> [pattern]\n",
    "       Rscript dev/snapshots.R compare <label1> <label2>",
    call. = FALSE
  )
}
root <- file.path("dev", "snapshots")

# Compare ----

if (args[[1]] == "compare") {
  if (length(args) < 3) stop("compare needs two labels", call. = FALSE)
  a <- file.path(root, args[[2]])
  b <- file.path(root, args[[3]])
  for (d in c(a, b)) if (!dir.exists(d)) stop("No snapshots in ", d, call. = FALSE)
  fa <- list.files(a)
  fb <- list.files(b)
  only_a <- setdiff(fa, fb)
  only_b <- setdiff(fb, fa)
  if (length(only_a)) cat("Only in", args[[2]], ":", only_a, "\n")
  if (length(only_b)) cat("Only in", args[[3]], ":", only_b, "\n")
  changed <- character(0)
  for (f in intersect(fa, fb)) {
    la <- readLines(file.path(a, f), encoding = "UTF-8")
    lb <- readLines(file.path(b, f), encoding = "UTF-8")
    if (!identical(la, lb)) changed <- c(changed, f)
  }
  cat(length(intersect(fa, fb)), "cases compared,", length(changed), "changed\n")
  for (f in changed) {
    cat("\n=====", f, "=====\n")
    system2(
      "git",
      c("diff", "--no-index", "--no-color", "--unified=1", "--no-prefix",
        shQuote(file.path(a, f)), shQuote(file.path(b, f))),
      stdout = ""
    )
  }
  quit(status = as.integer(length(changed) + length(only_a) + length(only_b) > 0))
}

# Record ----

label <- args[[2]]
pattern <- if (length(args) >= 3) args[[3]] else "."
out_dir <- file.path(root, label)
is_worker <- args[[1]] == "group"

if (is_worker) {
  Sys.setenv(NOT_CRAN = "true")
  options(width = 200, warn = 1, apa7.print = "tibble")
  library(apa7, lib.loc = Sys.getenv("APA7_SNAPSHOT_LIB"))
}

# The cells (one row per line), the note (one sentence per line), and the
# names of the attributes the table carries
snapshot_lines <- function(x) {
  if (!is.data.frame(x)) {
    return(c("(not a data frame)", utils::capture.output(print(x))))
  }
  d <- as.data.frame(x, stringsAsFactors = FALSE)
  d[] <- lapply(d, \(v) ifelse(is.na(v), "NA", as.character(v)))
  cells <- c(
    paste(names(d), collapse = " | "),
    if (nrow(d) > 0) apply(d, 1, paste, collapse = " | ")
  )
  note <- tryCatch(
    apa_note(x, collapse = NULL),
    error = function(e) paste("(no note:", conditionMessage(e), ")")
  )
  attrs <- setdiff(names(attributes(x)), c("names", "row.names", "class"))
  c(
    paste("class:", paste(class(x), collapse = ", ")),
    paste("attributes:", paste(sort(attrs), collapse = ", ")),
    "", "## Table", cells,
    "", "## Note", note,
    "", "## Values for apa_text()", text_lines(attr(x, "apa7_text", exact = TRUE))
  )
}

# The record that apa_text() reads (nested lists of values, not cells), one
# value per line, without functions and column formats
text_lines <- function(record, path = "") {
  if (is.null(record)) {
    return(character(0))
  }
  if (is.list(record)) {
    keys <- names(record) %||% rep("", length(record))
    keys <- ifelse(keys == "", seq_along(record), keys)
    return(unlist(Map(text_lines, record, paste0(path, "$", keys)), use.names = FALSE))
  }
  if (!is.atomic(record)) {
    return(character(0))
  }
  value <- if (is.double(record)) format(signif(record, 6), trim = TRUE) else as.character(record)
  paste0(path, ": ", paste(value, collapse = ", "))
}
`%||%` <- function(x, y) if (is.null(x)) y else x

missing_packages <- function(pkgs) {
  pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
}

# Run `expr` and return its snapshot, with warnings and errors recorded
run_case <- function(make) {
  warnings <- character(0)
  set.seed(1)
  lines <- withCallingHandlers(
    tryCatch(
      snapshot_lines(make()),
      error = function(e) paste("ERROR:", conditionMessage(e))
    ),
    warning = function(w) {
      warnings <<- c(warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    },
    message = function(m) invokeRestart("muffleMessage")
  )
  if (length(warnings)) lines <- c(lines, "", "## Warnings", unique(warnings))
  lines
}

write_case <- function(name, lines) {
  path <- file.path(out_dir, paste0(name, ".txt"))
  con <- file(path, open = "w", encoding = "UTF-8")
  on.exit(close(con))
  writeLines(enc2utf8(lines), con, useBytes = TRUE)
}

# Model pairs ----
# Each pair is a smaller and a larger model of one class, fit on data shipped
# with R or the model's package. Each gives five cases: the larger model's
# parameters and performance, the list of both in rows and in columns, and
# apa_performance_comparison(), and two more: a list of the larger model alone
# (its test against the null model) and the comparison with metrics = "all".
# `extra` has other cases of the pair, as functions of the list of models.

pair <- function(name, pkgs, fit, extra = list()) {
  list(name = name, pkgs = pkgs, fit = fit, cases = c(pair_cases, extra))
}

# Models of different classes, which have no changes in fit: lists only
mixed_list <- function(name, pkgs, fit) {
  list(
    name = paste0("mixed-", name), pkgs = pkgs, fit = fit,
    cases = pair_cases[c("list-rows", "list-columns", "comparison", "comparison-all")]
  )
}

pair_cases <- list(
  parameters = \(m) apa_parameters(m[[2]]),
  performance = \(m) apa_performance(m[[2]]),
  `list-rows` = \(m) apa_parameters(m),
  `list-columns` = \(m) apa_parameters(m, performance_layout = "columns"),
  `list-one` = \(m) apa_parameters(m[2]),
  comparison = \(m) apa_performance_comparison(m),
  `comparison-all` = \(m) apa_performance_comparison(m, metrics = "all")
)

# Lists with other standard errors, whose tests use them or whose note says
# that they do not
with_vcov <- function(vcov) {
  list(
    `vcov-rows` = \(m) apa_parameters(m, vcov = vcov),
    `vcov-comparison` = \(m) apa_performance_comparison(m, vcov = vcov)
  )
}
with_se <- function(se) {
  list(
    `se-rows` = \(m) apa_parameters(m, se = se),
    `se-comparison` = \(m) apa_performance_comparison(m, se = se)
  )
}

# The models are those of the shared checks in the tests
source(file.path("tests", "testthat", "helper-models.R"), encoding = "UTF-8")

# Other cases of some examples
extra_cases <- list(
  lm = with_vcov("HC3"),
  `glm-binomial` = with_vcov("HC0"),
  polr = with_vcov(stats::vcov),
  `lmer-fixed` = with_vcov(\(x, ...) as.matrix(stats::vcov(x))),
  survreg = with_vcov(\(x, ...) stats::vcov(x)),
  rq = with_se("iid"),
  lmrob = with_vcov(\(x, ...) stats::vcov(x)),
  gee = with_se("naive"),
  plm = with_vcov(\(x, ...) plm::vcovHC(x)),
  ivreg = with_vcov("HC1"),
  fixest = with_vcov("hetero")
)
model_pairs <- lapply(unname(model_examples), \(e) pair(e$name, e$pkgs, e$fit, extra_cases[[e$name]]))

# Lists of models of different classes ----
# The defaults come from the first kind that fits every model of the list
# (e.g., a gam is also a glm), so these change if models are matched to kinds
# one at a time.

model_pairs <- c(model_pairs, list(
  mixed_list("lm-glm", character(0), \() list(
    lm(mpg ~ wt, mtcars), glm(am ~ wt, binomial, mtcars)
  )),
  mixed_list("glm-links", character(0), \() list(
    glm(am ~ wt, binomial, mtcars), glm(am ~ wt + hp, binomial("probit"), mtcars)
  )),
  mixed_list("lm-mlm", character(0), \() list(
    lm(mpg ~ wt, mtcars), lm(cbind(mpg, disp) ~ wt, mtcars)
  )),
  mixed_list("poisson-negbin", "MASS", \() list(
    glm(Days ~ Sex, poisson, MASS::quine), MASS::glm.nb(Days ~ Sex + Age, MASS::quine)
  )),
  mixed_list("lm-rlm", "MASS", \() list(
    lm(stack.loss ~ Air.Flow, stackloss), MASS::rlm(stack.loss ~ Air.Flow + Water.Temp, stackloss)
  )),
  mixed_list("lm-lmrob", "robustbase", \() list(
    lm(mpg ~ wt, mtcars), robustbase::lmrob(mpg ~ wt + hp, mtcars)
  )),
  mixed_list("glm-glmrob", "robustbase", \() list(
    glm(breaks ~ wool, poisson, warpbreaks), robustbase::glmrob(breaks ~ wool + tension, poisson, warpbreaks)
  )),
  mixed_list("glm-gam", "mgcv", \() list(
    glm(carb ~ wt, poisson, mtcars), mgcv::gam(carb ~ s(wt, k = 5) + hp, poisson, mtcars)
  )),
  mixed_list("glm-logistf", "logistf", \() list(
    glm(am ~ wt, binomial, mtcars), logistf::logistf(am ~ wt + hp, mtcars)
  )),
  mixed_list("glm-geeglm", "geepack", \() list(
    glm(Weight ~ Time, data = geepack::dietox),
    geepack::geeglm(Weight ~ Time, id = Pig, data = geepack::dietox, corstr = "exchangeable")
  )),
  mixed_list("glm-svyglm", "survey", \() {
    des <- survey_design()
    list(glm(api00 ~ ell, data = des$variables), survey::svyglm(api00 ~ ell + meals, des))
  }),
  mixed_list("polr-clm", c("MASS", "ordinal"), \() list(
    MASS::polr(rating ~ temp, data = ordinal::wine, Hess = TRUE),
    ordinal::clm(rating ~ temp + contact, data = ordinal::wine)
  )),
  mixed_list("clm-clmm", "ordinal", \() list(
    ordinal::clm(rating ~ temp, data = ordinal::wine),
    ordinal::clmm(rating ~ temp + (1 | judge), data = ordinal::wine)
  )),
  mixed_list("lm-lmer", "lme4", \() list(
    lm(Reaction ~ Days, lme4::sleepstudy), lme4::lmer(Reaction ~ Days + (1 | Subject), lme4::sleepstudy)
  )),
  mixed_list("lmer-rlmer", c("lme4", "robustlmm"), \() list(
    lme4::lmer(Reaction ~ Days + (1 | Subject), lme4::sleepstudy),
    robustlmm::rlmer(Reaction ~ Days + (1 | Subject), lme4::sleepstudy)
  )),
  mixed_list("coxph-survreg", "survival", \() list(
    survival::coxph(survival::Surv(time, status) ~ age, survival::lung),
    survival::survreg(survival::Surv(time, status) ~ age + sex, survival::lung)
  )),
  mixed_list("coxph-svycoxph", c("survival", "survey"), \() {
    des <- survey::svydesign(id = ~1, weights = ~w, data = transform(survival::lung, w = 1 + sex / 2))
    list(
      survival::coxph(survival::Surv(time, status) ~ age, survival::lung),
      survey::svycoxph(survival::Surv(time, status) ~ age + sex, design = des)
    )
  }),
  mixed_list("survreg-tobit", c("survival", "AER"), \() {
    d <- pkg_data("Affairs", "AER")
    list(
      survival::survreg(survival::Surv(affairs + 1) ~ age, d),
      AER::tobit(affairs ~ age + yearsmarried, data = d)
    )
  }),
  mixed_list("zeroinfl-hurdle", "pscl", \() list(
    pscl::zeroinfl(art ~ fem, pscl::bioChemists), pscl::hurdle(art ~ fem + ment, pscl::bioChemists)
  )),
  mixed_list("ivreg-fixest", c("ivreg", "fixest"), \() list(
    ivreg::ivreg(mpg ~ wt | hp, data = mtcars), fixest::feols(mpg ~ wt | cyl, mtcars)
  ))
))

# Other tables ----

cars3 <- mtcars[, c("mpg", "wt", "hp", "qsec")]
cars_missing <- cars3
cars_missing$wt[1:4] <- NA
two_samples <- list(Automatic = cars3[mtcars$am == 0, ], Manual = cars_missing[mtcars$am == 1, 4:1])
pupils <- function() {
  d <- as.data.frame(nlme::bdf)[c("schoolNR", "IQ.verb", "ses", "langPOST")]
  d$size <- stats::ave(d$ses, d$schoolNR, FUN = length)
  d
}
two_sequences <- function() {
  sequence <- \(d) list(
    Weight = lm(mpg ~ wt, d),
    Power = lm(mpg ~ wt + hp, d),
    Time = lm(mpg ~ wt + hp + qsec, d)
  )
  list(All = sequence(mtcars), Light = sequence(mtcars[mtcars$wt < 3.5, ])[1:2])
}

other_cases <- list(
  anova = list(character(0), \() apa_anova(lm(breaks ~ wool * tension, warpbreaks))),
  `anova-lmer` = list("lme4", \() apa_anova(lme4::lmer(Reaction ~ Days + (1 | Subject), lme4::sleepstudy))),
  descriptives = list(character(0), \() apa_descriptives(mtcars[, c("mpg", "wt", "hp")])),
  cor = list(character(0), \() apa_cor(mtcars[, c("mpg", "wt", "hp")])),
  `cor-bold` = list(character(0), \() apa_cor(cars3, bold_significant = TRUE)),
  `cor-plain` = list(character(0), \() apa_cor(cars3, star_significant = FALSE, summary_functions = NULL)),
  `cor-reliability` = list(character(0), \() apa_cor(cars3, reliability = c(mpg = .9, hp = .85))),
  `cor-reliability-bold` = list(character(0), \() apa_cor(cars3, reliability = c(mpg = .9), bold_significant = TRUE)),
  `cor-summaries` = list(character(0), \() apa_cor(
    cars_missing,
    summary_functions = c("n", "M", "SD", "Range"), labels = c(mpg = "Miles per gallon"), digits = 3
  )),
  `cor-empty-stars` = list(character(0), \() apa_cor(cars3, keep_empty_star_columns = TRUE, alpha = c(.01, .001))),
  `cor-not-significant` = list(character(0), \() apa_cor(cars3[1:5, ], alpha = 1e-8)),
  `cor-spearman-partial` = list("ppcor", \() apa_cor(cars3, method = "spearman", partial = TRUE, p_adjust = "holm")),
  `cor-correlation` = list(character(0), \() apa_cor(correlation::correlation(cars3))),
  `cor-samples` = list(character(0), \() apa_cor(two_samples)),
  `cor-samples-bold` = list(character(0), \() apa_cor(two_samples, bold_significant = TRUE)),
  `cor-samples-plain` = list(character(0), \() apa_cor(two_samples, summary_functions = NULL, star_significant = FALSE)),
  `cor-samples-empty-stars` = list(character(0), \() apa_cor(two_samples, keep_empty_star_columns = TRUE, p_adjust = "holm")),
  `cor-samples-correlation` = list(character(0), \() apa_cor(lapply(two_samples, correlation::correlation))),
  `cor-three-samples` = list(character(0), \() apa_cor(split(iris[1:4], iris$Species))),
  `cor-three-samples-bold` = list(character(0), \() apa_cor(split(iris[1:4], iris$Species), bold_significant = TRUE)),
  `cor-by` = list(c("lme4", "nlme"), \() apa_cor(pupils(), by = "schoolNR")),
  `cor-by-bold` = list(c("lme4", "nlme"), \() apa_cor(pupils(), by = "schoolNR", bold_significant = TRUE)),
  `cor-by-summaries` = list(c("lme4", "nlme"), \() apa_cor(pupils(), by = "schoolNR", summary_functions = c("n", "Range"), p_adjust = "holm")),
  `cor-sets` = list(character(0), \() apa_cor(cars_missing, columns = c("mpg", "qsec"))),
  `cor-sets-ci` = list(character(0), \() apa_cor(cars3, columns = c("mpg", "qsec"), show_ci = TRUE, partial = TRUE, p_adjust = "holm")),
  `cor-sets-bold` = list(character(0), \() apa_cor(cars3, columns = "mpg", bold_significant = TRUE, summary_functions = c("n", "Range"))),
  `cor-sets-correlation` = list(character(0), \() apa_cor(correlation::correlation(cars3[1:2], cars3[3:4], method = "spearman"))),
  sequences = list(character(0), \() apa_performance_comparison(two_sequences())),
  `sequences-all` = list(character(0), \() apa_performance_comparison(two_sequences(), metrics = "all")),
  `sequences-first` = list(character(0), \() apa_performance_comparison(two_sequences(), compare_with = "first")),
  `parameters-sequences` = list(character(0), \() apa_parameters(two_sequences())),
  `parameters-sequences-columns` = list(character(0), \() apa_parameters(
    two_sequences(), models = "columns", predictor_parameters = "Coefficient_SE", starred = "Coefficient",
    predictor_headings = list(Engine = "hp", Other = c("qsec", "wt"))
  )),
  `parameters-estimate-ci` = list(character(0), \() apa_parameters(
    list(lm(mpg ~ wt, mtcars), lm(mpg ~ wt + hp, mtcars)),
    models = "columns", predictor_parameters = "Coefficient_CI", starred = "Coefficient"
  )),
  `headings-lm` = list(character(0), \() apa_parameters(
    lm(mpg ~ wt + factor(cyl) + hp * am, mtcars),
    predictor_headings = list(Controls = c("am", "cyl"), Engine = c("hp", "hp:am"))
  )),
  `headings-side-by-side` = list(character(0), \() apa_parameters(
    list(lm(mpg ~ wt, mtcars), lm(mpg ~ wt + hp + am, mtcars)),
    models = "columns", predictor_headings = list(Controls = c("am", "wt"), Engine = "hp")
  )),
  `htest-t` = list(character(0), \() apa_htest(mtcars, mpg ~ am)),
  `htest-studies` = list(character(0), \() apa_htest(split(mtcars, mtcars$am), mpg + hp ~ vs)),
  `htest-studies-one` = list(character(0), \() apa_htest(split(mtcars, mtcars$am), mpg ~ vs)),
  chisq = list(character(0), \() apa_chisq(mtcars, am, vs)),
  means = list("modelbased", \() apa_means(lm(breaks ~ tension, warpbreaks), by = "tension")),
  `means-letters` = list("modelbased", \() apa_means(
    lm(breaks ~ wool * tension, warpbreaks), by = c("wool", "tension"), letters = TRUE, p_adjust = "tukey"
  )),
  `list-lm-lmer` = list("lme4", \() apa_parameters(list(
    lm(Reaction ~ Days, lme4::sleepstudy),
    lme4::lmer(Reaction ~ Days + (Days | Subject), lme4::sleepstudy)
  ))),
  `list-lm-lmer-columns` = list("lme4", \() apa_parameters(
    list(lm(Reaction ~ Days, lme4::sleepstudy), lme4::lmer(Reaction ~ Days + (Days | Subject), lme4::sleepstudy)),
    models = "columns"
  )),
  `means-outcomes` = list("modelbased", \() apa_means(
    list(lm(breaks ~ wool * tension, warpbreaks), Root = lm(sqrt(breaks) ~ wool * tension, warpbreaks)),
    by = c("wool", "tension"), letters = TRUE
  )),
  `means-outcomes-columns` = list("modelbased", \() apa_means(
    list(lm(breaks ~ wool * tension, warpbreaks), Root = lm(sqrt(breaks) ~ wool * tension, warpbreaks)),
    by = c("wool", "tension"), letters = TRUE, outcomes = "columns"
  )),
  `slopes-outcomes` = list("modelbased", \() apa_slopes(
    list(lm(mpg ~ wt * hp, mtcars), Time = lm(qsec ~ wt * hp, mtcars[-1, ])), trend = "wt", by = "hp"
  )),
  `slopes-outcomes-columns` = list("modelbased", \() apa_slopes(
    list(lm(mpg ~ wt * hp, mtcars), Time = lm(qsec ~ wt * hp, mtcars[-1, ])),
    trend = "wt", by = "hp", outcomes = "columns", starred = "Estimate"
  )),
  contrasts = list("modelbased", \() apa_contrasts(lm(breaks ~ tension, warpbreaks), contrast = "tension")),
  `contrasts-outcomes` = list("modelbased", \() apa_contrasts(
    list(lm(breaks ~ tension, warpbreaks), Root = lm(sqrt(breaks) ~ tension, warpbreaks)),
    contrast = "tension", p_adjust = "holm"
  )),
  `contrasts-outcomes-columns` = list("modelbased", \() apa_contrasts(
    list(lm(breaks ~ tension, warpbreaks), Root = lm(sqrt(breaks) ~ tension, warpbreaks)),
    contrast = "tension", contrasts = "columns", starred = "Estimate"
  )),
  `contrasts-ratios` = list("modelbased", \() apa_contrasts(
    lm(log(breaks) ~ tension, warpbreaks),
    contrast = "tension",
    transform = TRUE
  )),
  `slopes-ratios` = list("modelbased", \() apa_slopes(lm(log(mpg) ~ wt, mtcars), trend = "wt", transform = TRUE)),
  loadings = list("psych", \() apa_loadings(psych::fa(psych::bfi[, 1:10], nfactors = 2))),
  lavaan = list("lavaan", \() apa_parameters(lavaan::cfa(
    "visual =~ x1 + x2 + x3\ntextual =~ x4 + x5 + x6",
    lavaan::HolzingerSwineford1939
  ))),
  `lavaan-outcomes` = list("lavaan", \() apa_parameters(lavaan::sem(
    "x7 ~ x4 + ageyr\nx4 ~ x1 + ageyr",
    lavaan::HolzingerSwineford1939
  ), outcomes = "columns")),
  `lavaan-loadings-groups` = list("lavaan", \() apa_loadings(lavaan::cfa(
    "visual =~ x1 + x2 + x3\ntextual =~ x4 + x5 + x6",
    lavaan::HolzingerSwineford1939,
    group = "school",
    group.equal = "loadings"
  ))),
  `lavaan-performance` = list("lavaan", \() apa_performance(lavaan::cfa(
    "visual =~ x1 + x2 + x3\ntextual =~ x4 + x5 + x6",
    lavaan::HolzingerSwineford1939
  )))
)

# Record every group, several at a time ----

groups <- c(vapply(model_pairs, \(p) p$name, ""), "other")
group_cases <- c(
  lapply(model_pairs, \(p) paste(p$name, names(p$cases), sep = "-")),
  list(names(other_cases))
)
stopifnot(!anyDuplicated(unlist(group_cases)))

if (!is_worker) {
  lib <- tempfile("apa7-lib")
  dir.create(lib)
  installed <- system2(
    file.path(R.home("bin"), "R"),
    c("CMD", "INSTALL", "--no-docs", "--no-test-load", "--no-multiarch", paste0("--library=", shQuote(lib)), "."),
    stdout = file.path(lib, "install.log"), stderr = file.path(lib, "install.log")
  )
  if (installed != 0) {
    stop("apa7 did not install:\n", paste(readLines(file.path(lib, "install.log")), collapse = "\n"), call. = FALSE)
  }

  # Replace only the cases this run records
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  old <- list.files(out_dir, pattern = "[.]txt$")
  unlink(file.path(out_dir, old[grepl(pattern, sub("[.]txt$", "", old))]))

  expected <- grep(pattern, unlist(group_cases), value = TRUE)
  waiting <- groups[vapply(group_cases, \(x) any(grepl(pattern, x)), NA)]
  # The slowest first, so that none is left running alone at the end
  waiting <- c(intersect(c("rlmer", "mira-lmer", "mixed-lmer-rlmer", "stanreg", "glmer"), waiting), waiting)
  waiting <- unique(waiting)
  cores <- parallel::detectCores()
  workers <- as.integer(Sys.getenv("APA7_SNAPSHOT_WORKERS", max(1, min(8, cores %/% 2, na.rm = TRUE))))
  running <- list()
  failed <- character(0)
  while (length(waiting) || length(running)) {
    while (length(waiting) && length(running) < workers) {
      g <- waiting[[1]]
      waiting <- waiting[-1]
      log <- tempfile(fileext = ".log")
      running[[g]] <- list(log = log, start = Sys.time(), process = processx::process$new(
        file.path(R.home("bin"), "Rscript"),
        c("dev/snapshots.R", "group", label, pattern, g),
        stdout = log, stderr = "2>&1", cleanup_tree = TRUE,
        # One thread each, so that the processes do not compete
        env = c("current", APA7_SNAPSHOT_LIB = lib, OMP_NUM_THREADS = "1", OPENBLAS_NUM_THREADS = "1", OMP_THREAD_LIMIT = "1")
      ))
    }
    Sys.sleep(.2)
    for (g in names(running)) {
      r <- running[[g]]
      if (r$process$is_alive()) next
      ok <- identical(r$process$get_exit_status(), 0L)
      cat(sprintf("%-22s %4.0f s%s\n", g, as.numeric(Sys.time() - r$start, units = "secs"), if (ok) "" else "  FAILED"))
      if (!ok) {
        failed <- c(failed, g)
        cat(utils::tail(readLines(r$log, warn = FALSE), 10), sep = "\n")
      }
      running[[g]] <- NULL
    }
  }

  files <- file.path(out_dir, paste0(expected, ".txt"))
  lost <- expected[!file.exists(files)]
  first <- vapply(files[file.exists(files)], \(f) readLines(f, n = 1, encoding = "UTF-8"), "")
  errors <- startsWith(first, "ERROR")
  skipped <- startsWith(first, "SKIPPED")
  cat(
    "\nRecorded", sum(!errors & !skipped), "cases,", sum(errors), "with errors,",
    sum(skipped), "skipped, in", out_dir, "\n"
  )
  if (length(lost)) cat("NOT RECORDED:", lost, "\n")
  quit(status = as.integer(length(failed) + length(lost) > 0))
}

# Record one group ----

group <- args[[4]]
record <- function(name, pkgs, make) {
  if (!grepl(pattern, name)) return(invisible())
  missing <- missing_packages(pkgs)
  write_case(name, if (length(missing)) {
    paste("SKIPPED: not installed:", paste(missing, collapse = ", "))
  } else {
    run_case(make)
  })
}

if (group == "other") {
  for (n in names(other_cases)) {
    record(n, other_cases[[n]][[1]], other_cases[[n]][[2]])
  }
} else {
  p <- model_pairs[[match(group, groups)]]
  fits <- NULL
  if (length(missing_packages(p$pkgs)) == 0) {
    set.seed(1)
    fits <- tryCatch(
      suppressWarnings(suppressMessages(p$fit())),
      error = function(e) e
    )
  }
  for (k in names(p$cases)) {
    f <- p$cases[[k]]
    make <- if (inherits(fits, "error")) {
      \() stop("fitting the models failed: ", conditionMessage(fits))
    } else {
      \() f(fits)
    }
    record(paste(p$name, k, sep = "-"), p$pkgs, make)
  }
}
