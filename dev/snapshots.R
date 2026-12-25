# Before-and-after snapshots of apa7 tables and notes
#
# The tests check chosen values and note phrases, not whole tables, so a
# refactor can change a header, a column order, or a note sentence without
# failing a test. This script renders the cells and note of a fixed set of
# tables (each model class alone, in lists of models in rows and columns, and
# in apa_performance_comparison(), plus a few other table functions) and
# compares two runs.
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
# skipped, so compare runs made with the same packages installed; compare
# lists cases skipped in one run but not the other. Models are fit with
# fixed seeds; Bayesian models are left out because they are slow.

args <- commandArgs(trailingOnly = TRUE)
if (length(args) < 2 || !args[[1]] %in% c("record", "compare")) {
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
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
# Replace only the cases this run records
old <- list.files(out_dir, pattern = "[.]txt$")
unlink(file.path(out_dir, old[grepl(pattern, sub("[.]txt$", "", old))]))

Sys.setenv(NOT_CRAN = "true")
options(width = 200, warn = 1, apa7.print = "tibble")
pkgload::load_all(".", quiet = TRUE)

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
    "", "## Note", note
  )
}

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
# apa_performance_comparison().

pair <- function(name, pkgs, fit) list(name = name, pkgs = pkgs, fit = fit)

# A data set of a package, whether or not the package exports it
pkg_data <- function(name, package) {
  e <- new.env()
  utils::data(list = name, package = package, envir = e)
  e[[name]]
}

survey_design <- function() {
  utils::data(api, package = "survey", envir = e <- new.env())
  survey::svydesign(id = ~1, strata = ~stype, weights = ~pw, data = e$apistrat, fpc = ~fpc)
}

model_pairs <- list(
  pair("lm", character(0), \() list(
    lm(mpg ~ wt, mtcars),
    lm(mpg ~ wt + hp, mtcars)
  )),
  pair("glm-binomial", character(0), \() list(
    glm(am ~ wt, binomial, mtcars),
    glm(am ~ wt + hp, binomial, mtcars)
  )),
  pair("glm-poisson", character(0), \() list(
    glm(breaks ~ wool, poisson, warpbreaks),
    glm(breaks ~ wool + tension, poisson, warpbreaks)
  )),
  pair("mlm", character(0), \() list(
    lm(cbind(mpg, disp) ~ wt, mtcars),
    lm(cbind(mpg, disp) ~ wt + hp, mtcars)
  )),
  pair("polr", "MASS", \() list(
    MASS::polr(Sat ~ Infl, weights = Freq, data = MASS::housing, Hess = TRUE),
    MASS::polr(Sat ~ Infl + Type, weights = Freq, data = MASS::housing, Hess = TRUE)
  )),
  pair("rlm", "MASS", \() list(
    MASS::rlm(stack.loss ~ Air.Flow, stackloss),
    MASS::rlm(stack.loss ~ Air.Flow + Water.Temp, stackloss)
  )),
  pair("clm", "ordinal", \() list(
    ordinal::clm(rating ~ temp, data = ordinal::wine),
    ordinal::clm(rating ~ temp + contact, data = ordinal::wine)
  )),
  pair("clmm", "ordinal", \() list(
    ordinal::clmm(rating ~ temp + (1 | judge), data = ordinal::wine),
    ordinal::clmm(rating ~ temp + contact + (1 | judge), data = ordinal::wine)
  )),
  pair("multinom", "nnet", \() list(
    nnet::multinom(Species ~ Sepal.Length, iris, trace = FALSE),
    nnet::multinom(Species ~ Sepal.Length + Sepal.Width, iris, trace = FALSE)
  )),
  pair("lmer", "lme4", \() list(
    lme4::lmer(Reaction ~ 1 + (1 | Subject), lme4::sleepstudy),
    lme4::lmer(Reaction ~ Days + (1 | Subject), lme4::sleepstudy)
  )),
  pair("glmer", "lme4", \() list(
    lme4::glmer(cbind(incidence, size - incidence) ~ 1 + (1 | herd), lme4::cbpp, binomial),
    lme4::glmer(cbind(incidence, size - incidence) ~ period + (1 | herd), lme4::cbpp, binomial)
  )),
  pair("glmmTMB", "glmmTMB", \() list(
    glmmTMB::glmmTMB(Reaction ~ 1 + (1 | Subject), lme4::sleepstudy),
    glmmTMB::glmmTMB(Reaction ~ Days + (1 | Subject), lme4::sleepstudy)
  )),
  pair("lme", "nlme", \() list(
    nlme::lme(distance ~ 1, random = ~ 1 | Subject, data = nlme::Orthodont),
    nlme::lme(distance ~ age, random = ~ 1 | Subject, data = nlme::Orthodont)
  )),
  pair("gls", "nlme", \() list(
    nlme::gls(follicles ~ 1, nlme::Ovary, correlation = nlme::corAR1(form = ~ 1 | Mare)),
    nlme::gls(follicles ~ sin(2 * pi * Time), nlme::Ovary, correlation = nlme::corAR1(form = ~ 1 | Mare))
  )),
  pair("gam", "mgcv", \() list(
    mgcv::gam(mpg ~ s(wt, k = 5), data = mtcars),
    mgcv::gam(mpg ~ s(wt, k = 5) + s(hp, k = 5), data = mtcars)
  )),
  pair("betareg", "betareg", \() {
    d <- pkg_data("GasolineYield", "betareg")
    list(betareg::betareg(yield ~ temp, d), betareg::betareg(yield ~ temp + pressure, d))
  }),
  pair("coxph", "survival", \() list(
    survival::coxph(survival::Surv(time, status) ~ age, survival::lung),
    survival::coxph(survival::Surv(time, status) ~ age + sex, survival::lung)
  )),
  pair("survreg", "survival", \() list(
    survival::survreg(survival::Surv(time, status) ~ age, survival::lung),
    survival::survreg(survival::Surv(time, status) ~ age + sex, survival::lung)
  )),
  pair("tobit", "AER", \() {
    d <- pkg_data("Affairs", "AER")
    list(AER::tobit(affairs ~ age, data = d), AER::tobit(affairs ~ age + yearsmarried, data = d))
  }),
  pair("zeroinfl", "pscl", \() list(
    pscl::zeroinfl(art ~ fem, pscl::bioChemists),
    pscl::zeroinfl(art ~ fem + ment, pscl::bioChemists)
  )),
  pair("hurdle", "pscl", \() list(
    pscl::hurdle(art ~ fem, pscl::bioChemists),
    pscl::hurdle(art ~ fem + ment, pscl::bioChemists)
  )),
  pair("rq", "quantreg", \() list(
    quantreg::rq(mpg ~ wt, tau = .5, data = mtcars),
    quantreg::rq(mpg ~ wt + hp, tau = .5, data = mtcars)
  )),
  pair("lmrob", "robustbase", \() list(
    robustbase::lmrob(mpg ~ wt, mtcars),
    robustbase::lmrob(mpg ~ wt + hp, mtcars)
  )),
  pair("glmrob", "robustbase", \() list(
    robustbase::glmrob(breaks ~ wool, poisson, warpbreaks),
    robustbase::glmrob(breaks ~ wool + tension, poisson, warpbreaks)
  )),
  pair("geeglm", "geepack", \() list(
    geepack::geeglm(Weight ~ Time, id = Pig, data = geepack::dietox, corstr = "exchangeable"),
    geepack::geeglm(Weight ~ Time + Cu, id = Pig, data = geepack::dietox, corstr = "exchangeable")
  )),
  pair("gee", "gee", \() {
    d <- geepack::dietox
    utils::capture.output(m <- list(
      gee::gee(Weight ~ Time, id = Pig, data = d, corstr = "exchangeable"),
      gee::gee(Weight ~ Time + Cu, id = Pig, data = d, corstr = "exchangeable")
    ))
    m
  }),
  pair("svyglm", "survey", \() {
    des <- survey_design()
    list(survey::svyglm(api00 ~ ell, des), survey::svyglm(api00 ~ ell + meals, des))
  }),
  pair("svyglm-binomial", "survey", \() {
    des <- survey_design()
    list(
      survey::svyglm(I(sch.wide == "Yes") ~ ell, des, family = quasibinomial),
      survey::svyglm(I(sch.wide == "Yes") ~ ell + meals, des, family = quasibinomial)
    )
  }),
  pair("plm", "plm", \() {
    d <- pkg_data("Grunfeld", "plm")
    list(
      plm::plm(inv ~ value, d, model = "within", index = c("firm", "year")),
      plm::plm(inv ~ value + capital, d, model = "within", index = c("firm", "year"))
    )
  }),
  pair("rma", c("metafor", "metadat"), \() {
    d <- metafor::escalc("RR", ai = tpos, bi = tneg, ci = cpos, di = cneg, data = pkg_data("dat.bcg", "metadat"))
    list(metafor::rma(yi, vi, data = d), metafor::rma(yi, vi, mods = ~ablat, data = d))
  }),
  pair("mira", "mice", \() {
    imp <- mice::mice(mice::nhanes2, m = 5, seed = 1, printFlag = FALSE)
    list(with(imp, lm(chl ~ age)), with(imp, lm(chl ~ age + bmi)))
  }),
  pair("ivreg", "ivreg", \() {
    d <- pkg_data("SchoolingReturns", "ivreg")
    list(
      ivreg::ivreg(log(wage) ~ education | nearcollege, data = d),
      ivreg::ivreg(log(wage) ~ education + experience | nearcollege + experience, data = d)
    )
  }),
  pair("fixest", "fixest", \() list(
    fixest::feols(mpg ~ wt | cyl, mtcars),
    fixest::feols(mpg ~ wt + hp | cyl, mtcars)
  )),
  pair("lm_robust", "estimatr", \() list(
    estimatr::lm_robust(mpg ~ wt, mtcars),
    estimatr::lm_robust(mpg ~ wt + hp, mtcars)
  )),
  pair("logistf", "logistf", \() list(
    logistf::logistf(am ~ wt, mtcars),
    logistf::logistf(am ~ wt + hp, mtcars)
  )),
  pair("coxme", "coxme", \() list(
    coxme::coxme(survival::Surv(time, status) ~ age + (1 | inst), survival::lung),
    coxme::coxme(survival::Surv(time, status) ~ age + sex + (1 | inst), survival::lung)
  )),
  pair("rms-ols", "rms", \() list(
    rms::ols(mpg ~ wt, mtcars),
    rms::ols(mpg ~ wt + hp, mtcars)
  )),
  pair("rlmer", "robustlmm", \() list(
    robustlmm::rlmer(Reaction ~ 1 + (1 | Subject), lme4::sleepstudy),
    robustlmm::rlmer(Reaction ~ Days + (1 | Subject), lme4::sleepstudy)
  ))
)

pair_cases <- list(
  parameters = \(m) apa_parameters(m[[2]]),
  performance = \(m) apa_performance(m[[2]]),
  `list-rows` = \(m) apa_parameters(m),
  `list-columns` = \(m) apa_parameters(m, performance_layout = "columns"),
  comparison = \(m) apa_performance_comparison(m)
)

# Other tables ----

other_cases <- list(
  anova = list(character(0), \() apa_anova(lm(breaks ~ wool * tension, warpbreaks))),
  `anova-lmer` = list("lme4", \() apa_anova(lme4::lmer(Reaction ~ Days + (1 | Subject), lme4::sleepstudy))),
  descriptives = list(character(0), \() apa_descriptives(mtcars[, c("mpg", "wt", "hp")])),
  cor = list(character(0), \() apa_cor(mtcars[, c("mpg", "wt", "hp")])),
  `htest-t` = list(character(0), \() apa_htest(mtcars, mpg ~ am)),
  chisq = list(character(0), \() apa_chisq(mtcars, am, vs)),
  means = list("modelbased", \() apa_means(lm(breaks ~ tension, warpbreaks), by = "tension")),
  contrasts = list("modelbased", \() apa_contrasts(lm(breaks ~ tension, warpbreaks), contrast = "tension")),
  loadings = list("psych", \() apa_loadings(psych::fa(psych::bfi[, 1:10], nfactors = 2))),
  lavaan = list("lavaan", \() apa_parameters(lavaan::cfa(
    "visual =~ x1 + x2 + x3\ntextual =~ x4 + x5 + x6",
    lavaan::HolzingerSwineford1939
  ))),
  `lavaan-performance` = list("lavaan", \() apa_performance(lavaan::cfa(
    "visual =~ x1 + x2 + x3\ntextual =~ x4 + x5 + x6",
    lavaan::HolzingerSwineford1939
  )))
)

# Run ----

counts <- c(recorded = 0, skipped = 0, error = 0)
record <- function(name, pkgs, make) {
  if (!grepl(pattern, name)) return(invisible())
  missing <- missing_packages(pkgs)
  lines <- if (length(missing)) {
    counts[["skipped"]] <<- counts[["skipped"]] + 1
    paste("SKIPPED: not installed:", paste(missing, collapse = ", "))
  } else {
    l <- run_case(make)
    counts[[if (grepl("^ERROR", l[[1]])) "error" else "recorded"]] <<-
      counts[[if (grepl("^ERROR", l[[1]])) "error" else "recorded"]] + 1
    l
  }
  write_case(name, lines)
}

for (p in model_pairs) {
  names_p <- paste(p$name, names(pair_cases), sep = "-")
  if (!any(grepl(pattern, names_p))) next
  cat(p$name, "\n")
  fits <- NULL
  if (length(missing_packages(p$pkgs)) == 0) {
    set.seed(1)
    fits <- tryCatch(
      suppressWarnings(suppressMessages(p$fit())),
      error = function(e) e
    )
  }
  for (k in names(pair_cases)) {
    make <- if (inherits(fits, "error")) {
      err <- fits
      \() stop("fitting the models failed: ", conditionMessage(err))
    } else {
      local({
        f <- pair_cases[[k]]
        m <- fits
        \() f(m)
      })
    }
    record(paste(p$name, k, sep = "-"), p$pkgs, make)
  }
}

for (n in names(other_cases)) {
  if (!grepl(pattern, n)) next
  cat(n, "\n")
  record(n, other_cases[[n]][[1]], other_cases[[n]][[2]])
}

cat(
  "\nRecorded", counts[["recorded"]], "cases,", counts[["error"]], "with errors,",
  counts[["skipped"]], "skipped, in", out_dir, "\n"
)
