# Tables of several lists of models, e.g., several models of each outcome

d <- mtcars
outcomes <- list(
  Mileage = list(lm(mpg ~ wt, d), lm(mpg ~ wt + hp + am, d)),
  Speed = list(lm(qsec ~ wt, d), lm(qsec ~ wt + hp + am, d))
)
# Labels, with > for each level of indentation
rows <- function(x, column = 1) gsub("\u2003", ">", trimws(x[[column]], whitespace = "[ ]"))
cells <- function(x) gsub("[\u2000-\u200B ]", "", x)

test_that("models go side by side under each outcome", {
  skip_on_cran()
  x <- apa_parameters(outcomes, models = "columns")
  expect_s3_class(x, "apa7_tbl")
  expect_equal(rows(x), c("Constant", "Wt", "Hp", "Am", "*R*^2^", "&Delta;*R*^2^", "*F*", "*df*"))
  expect_equal(
    unique(sub("_[^_]*$", "", colnames(x)[-1])),
    c("Mileage_Model 1", "Mileage_Model 2", "Speed_Model 1", "Speed_Model 2")
  )
  # The values are those of the table of each outcome
  for (outcome in names(outcomes)) {
    own <- apa_parameters(outcomes[[outcome]], models = "columns")
    for (column in colnames(own)[-1]) {
      both <- x[[paste0(outcome, "_", column)]]
      expect_equal(cells(both[rows(x) %in% rows(own)]), cells(own[[column]][rows(own) %in% rows(x)]))
    }
  }
  # The tests are of models of the same outcome
  f <- anova(outcomes$Speed[[1]], outcomes$Speed[[2]])$F[2]
  expect_match(cells(x[["Speed_Model 2_*B*"]][rows(x) == "*F*"]), sprintf("%.2f", f), fixed = TRUE)
  expect_equal(cells(x[["Speed_Model 2_*B*"]][rows(x) == "*df*"]), "2,28")
  expect_match(gsub("\u00a0", " ", apa_note(x)), "*N* = 32.", fixed = TRUE)
  expect_no_match(apa_note(x), "different outcomes")
  # Three rows of headers
  ft <- apa_flextable(x)
  expect_equal(nrow(ft$header$dataset), 3)
})

test_that("the name of an outcome goes over all its models", {
  skip_on_cran()
  ft <- apa_flextable(apa_parameters(outcomes, models = "columns", predictor_parameters = "Coefficient_SE"))
  is_break <- grepl("^apa7breakcolumn", ft$col_keys)
  expect_equal(is_break, c(FALSE, FALSE, TRUE, FALSE, TRUE, FALSE, TRUE, FALSE))
  # The break columns within an outcome are under its name, and those between
  # outcomes are not
  expect_equal(unname(ft$header$spans$rows[1, ]), c(1, 3, 0, 0, 1, 3, 0, 0))
  expect_equal(unname(ft$header$spans$rows[2, ]), rep(1, 8))
  expect_equal(unname(ft$header$spans$columns[, 3]), c(1, 2, 0))
  expect_equal(unname(ft$header$spans$columns[, 5]), c(3, 0, 0))
  # Tables with two rows of headers are as they were
  two <- apa_flextable(apa_parameters(outcomes$Mileage, models = "columns"))
  expect_equal(unname(two$header$spans$rows[1, ]), c(1, 3, 0, 0, 1, 3, 0, 0))
})

test_that("models go in rows under each outcome", {
  skip_on_cran()
  x <- apa_parameters(outcomes)
  expect_equal(rows(x)[rows(x) != ""], c("Mileage", ">Model 1", ">Model 2", "Speed", ">Model 1", ">Model 2"))
  expect_equal(colnames(x), colnames(apa_parameters(outcomes$Mileage)))
  own <- apa_parameters(outcomes$Speed)
  at <- seq(which(rows(x) == "Speed") + 1, nrow(x))
  expect_equal(cells(x[["*B*"]][at]), cells(own[["*B*"]]))
  expect_equal(rows(x, 2)[at], rows(own, 2))
  expect_s3_class(apa_flextable(x), "flextable")
  # Fit statistics in columns
  y <- apa_parameters(outcomes, performance_layout = "columns")
  expect_true("*R*^2^" %in% colnames(y))
  expect_equal(unname(unlist(y[1, -1])), rep("", ncol(y) - 1))
})

test_that("predictors go under headings in the tables of several outcomes", {
  skip_on_cran()
  h <- list(Controls = "wt", Focal = c("hp", "drat"))
  models <- list(Mileage = outcomes$Mileage, Speed = list(lm(qsec ~ drat, d)))
  x <- apa_parameters(models, models = "columns", predictor_headings = h)
  expect_equal(rows(x)[1:7], c("Constant", "Am", "Controls", ">Wt", "Focal", ">Hp", ">Drat"))
  # "wt" is not in the models of the second outcome
  y <- apa_parameters(models, predictor_headings = h)
  expect_equal(sum(rows(y, 2) == "Controls"), 2)
  expect_equal(sum(rows(y, 2) == "Focal"), 2)
  expect_error(apa_parameters(models, predictor_headings = list(A = "disp")), "\"disp\", which is not in the models")
  # Tables made later check their predictors again
  expect_error(apa_parameters(outcomes$Speed, predictor_headings = list(A = "disp")), "not in the models")
})

test_that("arguments reach the table of each outcome", {
  skip_on_cran()
  x <- apa_parameters(
    outcomes,
    models = "columns",
    predictor_parameters = "Coefficient_SE",
    starred = "Coefficient",
    labels = c(hp = "Horsepower"),
    performance_parameters = "R2"
  )
  expect_equal(ncol(x), 5)
  expect_equal(rows(x), c("Constant", "Wt", "Horsepower", "Am", "*R*^2^"))
  expect_match(x[["Speed_Model 2_*B* (*SE*)"]][3], "*", fixed = TRUE)
  x <- apa_parameters(outcomes, models = "columns", performance_parameters = NA)
  expect_equal(rows(x), c("Constant", "Wt", "Hp", "Am"))
  skip_if_not_installed("sandwich")
  x <- apa_parameters(outcomes, vcov = ~cyl)
  expect_match(apa_note(x), "clustered by Cyl")
  own <- apa_parameters(outcomes$Mileage, vcov = ~cyl)
  expect_equal(cells(x[["*SE*"]][seq_len(nrow(own)) + 1]), cells(own[["*SE*"]]))
})

test_that("notes name the outcomes that differ", {
  skip_on_cran()
  d$wt[1:3] <- NA
  models <- list(
    Mileage = list(lm(mpg ~ hp, d), lm(mpg ~ hp + wt, d)),
    Speed = list(lm(qsec ~ hp, d))
  )
  x <- suppressWarnings(apa_parameters(models))
  note <- gsub("\u00a0", " ", apa_note(x))
  expect_match(note, "Mileage: *N* = 32 (Model 1) and 29 (Model 2). Speed: *N* = 32.", fixed = TRUE)
  expect_match(note, "Mileage: Changes in fit are not shown, because the models were fit to different cases.", fixed = TRUE)
  # Outcomes with their own sample size
  models <- list(Mileage = list(lm(mpg ~ hp, d)), Speed = list(lm(qsec ~ wt, d)))
  expect_match(gsub("\u00a0", " ", apa_note(apa_parameters(models))), "*N* = 32 (Mileage) and 29 (Speed).", fixed = TRUE)
  expect_no_match(gsub("\u00a0", " ", apa_note(x, exclude = "n")), "*N* =", fixed = TRUE)
})

test_that("apa_text() finds results of each outcome", {
  skip_on_cran()
  x <- apa_parameters(outcomes)
  expect_equal(apa_text(x, c("Speed", "Model 2", "hp")), apa_text(apa_parameters(outcomes$Speed), c("Model 2", "hp")))
  expect_equal(apa_text(x, c("Speed", "Model 2")), apa_text(apa_parameters(outcomes$Speed), "Model 2"))
  expect_error(apa_text(x, "hp"), "must name one of the lists of models first")
  expect_error(apa_text(x), "must name one of the lists of models first")
  expect_error(apa_text(x, "Speed"), "`row` is needed")
})

test_that("other kinds of models can have several outcomes", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  s <- lme4::sleepstudy
  s$other <- s$Reaction + rep(c(-20, 30, 5, 0, -15, 10), 30)
  mixed <- \(f) lme4::lmer(f, s)
  models <- list(
    Reaction = list(mixed(Reaction ~ 1 + (1 | Subject)), mixed(Reaction ~ Days + (1 | Subject))),
    Other = list(mixed(other ~ 1 + (1 | Subject)), mixed(other ~ Days + (1 | Subject)))
  )
  x <- apa_parameters(models, models = "columns")
  expect_equal(rows(x)[1:7], c(
    "Fixed effects", ">Constant", ">Days", "Random effects (*SD*)", ">Subject", ">>Constant", ">Residual"
  ))
  # Different kinds of models for each outcome
  models <- list(Mileage = outcomes$Mileage, Manual = list(glm(am ~ wt, binomial, d)))
  x <- apa_parameters(models, models = "columns")
  expect_true(all(c("Mileage_Model 1_*SE*", "Manual_Model 1_*OR*") %in% colnames(x)))
  expect_false("Mileage_Model 1_*OR*" %in% colnames(x))
  expect_match(apa_note(x), "odds ratio")
})

test_that("lists that cannot be combined give an error", {
  skip_on_cran()
  expect_error(apa_parameters(list(outcomes$Mileage, lm(mpg ~ wt, d))), "not both")
  expect_error(apa_parameters(list(A = outcomes$Mileage, A = outcomes$Speed)), "two named")
  expect_error(apa_parameters(list(A = outcomes$Mileage, B = list())), "has none")
  e <- expect_error(apa_parameters(list(A = list(1))), "table of \"A\" could not be made")
  expect_equal(rlang::call_name(e$call), "apa_parameters")
  # Lists without names
  expect_equal(rows(apa_parameters(unname(outcomes)))[1], "Sequence 1")
})
