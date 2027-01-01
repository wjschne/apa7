# Variable labels in data tables (FMT-9) ----

# Sets default labels for one test and restores the earlier ones afterward
local_labels <- function(labels, env = parent.frame()) {
  old <- apa7_defaults(labels = labels)
  withr::defer(do.call(apa7_defaults, old), envir = env)
}

test_that("apa_descriptives() uses default labels, which the call's labels override", {
  local_labels(c(mpg = "Miles per gallon", wt = "Weight"))
  d <- mtcars[, c("mpg", "wt", "hp")]
  expect_equal(
    sub(", .*$", "", apa_descriptives(d)$Variable),
    c("Miles per gallon", "Weight", "Hp")
  )
  expect_equal(
    sub(", .*$", "", apa_descriptives(d, labels = c(wt = "Weight (1000 lbs)"))$Variable),
    c("Miles per gallon", "Weight (1000 lbs)", "Hp")
  )
})

test_that("apa_chisq() uses default labels for the variable and the groups", {
  local_labels(c(am = "Transmission", vs = "Engine"))
  d <- mtcars
  d$am <- factor(d$am, labels = c("Automatic", "Manual"))
  d$vs <- factor(d$vs, labels = c("V-shaped", "Straight"))
  tbl <- apa_chisq(d, variable = vs, by = am)
  expect_equal(colnames(tbl)[1], "Engine")
  expect_match(apa_note(tbl), "Transmission", fixed = TRUE)
})

test_that("apa_cor() names variables by their labels", {
  local_labels(c(mpg = "Miles per gallon"))
  d <- mtcars[, c("mpg", "wt", "hp")]
  expect_equal(apa_cor(d)$Variable, c("Miles per gallon", "Wt", "Hp"))
  expect_equal(
    apa_cor(d, labels = c(hp = "Horsepower"), format_variable_names = FALSE)$Variable,
    c("Miles per gallon", "wt", "Horsepower")
  )
})

test_that("apa_htest() names outcomes, pairs, and groups by their labels", {
  local_labels(c(mpg = "Miles per gallon"))
  d <- mtcars
  d$am <- factor(d$am, labels = c("Automatic", "Manual"))
  tbl <- apa_htest(d, mpg + wt ~ am, labels = c(am = "Transmission"))
  expect_equal(tbl$Variable, c("Miles per gallon", "Wt"))
  expect_match(apa_note(tbl), "Transmission", fixed = TRUE)

  d_pre <- data.frame(pre = c(5, 6, 7, 8, 9, 6), post = c(6, 8, 7, 10, 11, 9))
  paired <- apa_htest(d_pre, Pair(pre, post) ~ 1, labels = c(pre = "Pretest", post = "Posttest"))
  expect_equal(paired$Variable, "Pretest vs. Posttest")
  expect_match(apa_note(paired), "compares Pretest with Posttest", fixed = TRUE)
})

test_that("apa_reliability() names items and scales by their labels", {
  skip_if_not_installed("psych")
  d <- psych::bfi[1:300, c("A1", "A2", "A3", "C1", "C2", "C3")]
  tbl <- apa_reliability(
    d,
    scales = list(agree = A1:A3, consc = C1:C3),
    reverse = A1,
    labels = c(agree = "Agreeableness", A2 = "Inquire about others' well-being")
  )
  expect_true(all(c("Agreeableness", "Consc", "Inquire about others' well-being", "A3") %in%
    trimws(gsub("\u2003", "", tbl$Item))))
})

test_that("apa_loadings() and apa_factor_cor() use labels for items and latent variables", {
  skip_if_not_installed("lavaan")
  model <- "visual =~ x1 + x2 + x3\n textual =~ x4 + x5 + x6"
  fit <- lavaan::cfa(model, data = lavaan::HolzingerSwineford1939)
  lab <- c(x1 = "Visual perception", visual = "Visual ability")
  loadings <- apa_loadings(fit, labels = lab)
  expect_true("Visual perception" %in% loadings$Variable)
  expect_true("Visual ability" %in% colnames(loadings))
  expect_true("Visual ability" %in% gsub("^[0-9]+\\.\\s*", "", apa_factor_cor(fit, labels = lab)[[1]]))
})

test_that("apa_collinearity() names terms by their variables' labels", {
  skip_if_not_installed("performance")
  fit <- lm(mpg ~ factor(cyl) + wt * hp, data = mtcars)
  tbl <- apa_collinearity(fit, labels = c(cyl = "Cylinders", hp = "Horsepower"))
  expect_true(all(c("Cylinders", "Horsepower", "Wt \u00D7 Horsepower") %in% tbl$Variable))
  raw <- apa_collinearity(fit, labels = c(hp = "Horsepower"), format_variable_names = FALSE)
  expect_true("wt:Horsepower" %in% raw$Variable)
})

# Variable labels in model tables (FMT-9) ----

d_lab <- mtcars
d_lab$cyl <- factor(d_lab$cyl)
d_lab$am <- factor(d_lab$am, labels = c("Automatic", "Manual"))
lab <- c(cyl = "Cylinders", wt = "Weight", mpg = "Miles per gallon", am = "Transmission")

test_that("apa_parameters() names terms by their variables' labels, not factor levels", {
  fit <- lm(mpg ~ cyl + wt * am, data = d_lab)
  expect_equal(
    apa_parameters(fit, labels = lab)$Variable,
    c("Constant", "Cylinders–6", "Cylinders–8", "Weight", "Transmission–Manual",
      "Weight × Transmission–Manual")
  )
  # The call's labels last only for the call
  expect_length(apa7:::active_labels(), 0)
})

test_that("default labels reach model tables, and the call's labels override them", {
  local_labels(c(wt = "Weight", cyl = "Cylinders"))
  fit <- lm(mpg ~ cyl + wt, data = d_lab)
  expect_equal(apa_parameters(fit)$Variable, c("Constant", "Cylinders–6", "Cylinders–8", "Weight"))
  expect_equal(
    apa_parameters(fit, labels = c(wt = "Weight (1000 lbs)"))$Variable[4],
    "Weight (1000 lbs)"
  )
  expect_equal(apa7:::active_labels(), c(wt = "Weight", cyl = "Cylinders"))
})

test_that("lists of models pass their labels to each model", {
  skip_on_cran()
  models <- list(A = lm(mpg ~ wt, data = d_lab), B = lm(mpg ~ wt + cyl, data = d_lab))
  v <- apa_parameters(models, labels = lab)$Variable
  expect_true(all(c("Weight", "Cylinders–6") %in% v))
  expect_false("Wt" %in% v)
})

test_that("labels that contain their variable's name are not labeled twice", {
  skip_on_cran()
  models <- list(lm(mpg ~ wt, data = mtcars), lm(mpg ~ wt * hp, data = mtcars))
  v <- trimws(apa_parameters(models, labels = c(hp = "Gross hp"))$Variable)
  expect_true(all(c("Gross hp", "Wt × Gross hp") %in% v))
  expect_false(any(grepl("Gross Gross", v, fixed = TRUE)))

  local_labels(c(hp = "Gross hp", wt = "wt (1000 lbs)"))
  tbl <- apa_parameters(lm(mpg ~ wt * hp, data = mtcars))
  expected <- c("Constant", "wt (1000 lbs)", "Gross hp", "wt (1000 lbs) × Gross hp")
  expect_equal(tbl$Variable, expected)
  expect_equal(apa_flextable(tbl)$body$dataset[[1]], expected)
})

test_that("apa_anova() names sources by their labels", {
  fit <- lm(mpg ~ cyl + wt * am, data = d_lab)
  expect_equal(
    apa_anova(fit, labels = lab)$Source,
    c("Cylinders", "Weight", "Transmission", "Weight × Transmission", "Error")
  )
})

test_that("apa_means() uses labels in headings and notes, even without formatting", {
  skip_on_cran()
  skip_if_not_installed("modelbased")
  fit <- lm(mpg ~ cyl + wt + am, data = d_lab)
  m <- apa_means(fit, by = am, labels = lab)
  expect_equal(colnames(m)[1], "Transmission")
  expect_match(apa_note(m), "estimated marginal means of Miles per gallon. Weight is held", fixed = TRUE)
  expect_equal(colnames(apa_means(fit, by = am, labels = lab, format_variable_names = FALSE))[1], "Transmission")
})

test_that("multivariate models head each outcome with its label", {
  fit <- lm(cbind(mpg, qsec) ~ wt, data = d_lab)
  v <- trimws(apa_parameters(fit, labels = lab)$Variable, whitespace = "[\\h\\v]")
  expect_equal(v[1:4], c("Miles per gallon", "Constant", "Weight", "Qsec"))
})

test_that("lavaan tables and notes name variables by their labels", {
  skip_if_not_installed("lavaan")
  fit <- lavaan::cfa("visual =~ x1 + x2 + x3", data = lavaan::HolzingerSwineford1939)
  sem_lab <- c(visual = "Visual ability", x1 = "Visual perception")
  tbl <- apa_parameters(fit, standardize = FALSE, labels = sem_lab)
  expect_true(any(grepl("Visual ability → Visual perception", tbl$Parameter, fixed = TRUE)))
  expect_match(apa_note(tbl), "the loading Visual ability → Visual perception was fixed at 1", fixed = TRUE)
})

test_that("invalid labels give a clear error in model tables", {
  expect_error(apa_parameters(lm(mpg ~ wt, d_lab), labels = "Weight"), "named by the variables")
})

test_that("notes formatted after the call still use the call's labels", {
  skip_if_not_installed("lavaan")
  fit <- lavaan::cfa(
    "vis =~ x1 + x2 + x3",
    data = lavaan::HolzingerSwineford1939,
    group = "school",
    group.equal = "loadings",
    group.partial = "vis=~x3"
  )
  tbl <- apa_parameters(fit, standardize = FALSE, labels = c(vis = "Visual ability", x3 = "Lozenges"))
  # apa_note() runs after apa_parameters() has returned
  expect_match(apa_note(tbl), "except Visual ability → Lozenges", fixed = TRUE)
})

# Label attributes, as in data imported from SPSS (FMT-9) ----

d_attr <- mtcars[, c("mpg", "wt", "hp")]
attr(d_attr$wt, "label") <- "Weight (1000 lbs)"
attr(d_attr$hp, "label") <- "Gross horsepower"

test_that("data tables use label attributes for variables no other label names", {
  expect_equal(
    sub(", .*$", "", apa_descriptives(d_attr)$Variable),
    c("Mpg", "Weight (1000 lbs)", "Gross horsepower")
  )
  expect_equal(apa_cor(d_attr)$Variable, c("Mpg", "Weight (1000 lbs)", "Gross horsepower"))
  # The call's labels and the default labels come before the attributes
  local_labels(c(hp = "Horsepower"))
  expect_equal(
    apa_cor(d_attr, labels = c(wt = "Weight"))$Variable,
    c("Mpg", "Weight", "Horsepower")
  )
})

test_that("model tables use the label attributes of the model's data", {
  fit <- lm(mpg ~ wt * hp, data = d_attr)
  expect_equal(
    apa_parameters(fit)$Variable,
    c("Constant", "Weight (1000 lbs)", "Gross horsepower", "Weight (1000 lbs) × Gross horsepower")
  )
  expect_equal(
    apa_anova(fit, labels = c(hp = "Horsepower"))$Source,
    c("Weight (1000 lbs)", "Horsepower", "Weight (1000 lbs) × Horsepower", "Error")
  )
  # Nothing is left in effect after the call
  expect_length(apa7:::active_labels(), 0)
})

test_that("apa7_defaults(label_attributes = FALSE) ignores label attributes", {
  old <- apa7_defaults(label_attributes = FALSE)
  withr::defer(do.call(apa7_defaults, old))
  expect_true(old$label_attributes)
  expect_equal(apa_cor(d_attr)$Variable, c("Mpg", "Wt", "Hp"))
  expect_equal(apa_parameters(lm(mpg ~ wt, data = d_attr))$Variable, c("Constant", "Wt"))
  expect_error(apa7_defaults(label_attributes = "yes"), "TRUE")
})

# The constant's beta (FMT-10) and apa_htest() names ----

test_that("the constant's beta is blank in linear, generalized linear, and list tables", {
  skip_on_cran()
  fit <- lm(mpg ~ wt + hp, data = mtcars)
  beta <- apa_parameters(fit)[["&beta;"]]
  expect_equal(trimws(beta[1]), "")
  expect_match(beta[2], ".63", fixed = TRUE)
  glm_beta <- apa_parameters(
    glm(mpg ~ wt, data = mtcars),
    predictor_parameters = c("Parameter", "Coefficient", "Std_Coefficient")
  )[["&beta;"]]
  expect_equal(trimws(glm_beta[1]), "")
  listed <- apa_parameters(list(lm(mpg ~ wt, data = mtcars), fit))
  expect_equal(trimws(listed[["&beta;"]][listed$Variable == "Constant"]), c("", ""))
})

test_that("apa_htest() formats names unless format_variable_names = FALSE, and labels apply either way", {
  d <- data.frame(
    life_sat = c(5, 6, 7, 8, 9, 6, 4, 5),
    self_esteem = c(3, 4, 5, 6, 5, 4, 3, 4),
    group = rep(c("A", "B"), 4)
  )
  expect_equal(apa_htest(d, life_sat + self_esteem ~ group)$Variable, c("Life sat", "Self esteem"))
  expect_equal(
    apa_htest(d, life_sat + self_esteem ~ group, format_variable_names = FALSE,
              labels = c(self_esteem = "Self-esteem"))$Variable,
    c("life_sat", "Self-esteem")
  )
})

test_that("labels apply to variables with periods or underscores in their names", {
  # parameters writes them with spaces in model terms ("avg ed")
  set.seed(1)
  d <- data.frame(
    y = rnorm(30), avg.ed = rnorm(30), read_comp = rnorm(30),
    g.x = factor(rep(c("a", "b"), 15)), z = rnorm(30)
  )
  fit <- lm(y ~ avg.ed + read_comp + g.x + avg.ed:z, data = d)
  v <- apa_parameters(fit, labels = c(avg.ed = "Parent education", read_comp = "Reading", g.x = "Group"))$Variable
  expect_equal(v, c("Constant", "Parent education", "Reading", "Group\u2013B", "Parent education \u00D7 Z"))
  # Without labels, the names are formatted as before
  expect_equal(apa_parameters(lm(y ~ avg.ed + read_comp, data = d))$Variable, c("Constant", "Avg ed", "Read comp"))
})

test_that("transformed predictors are labeled as the variable with its transform", {
  skip_on_cran()
  d <- mtcars
  d$gear <- factor(d$gear)
  fit <- lm(mpg ~ log(hp) + sqrt(disp) + log1p(cyl) + gear + log(hp):gear, data = d)
  expect_equal(
    apa_parameters(fit)$Variable,
    c("Constant", "Hp (log)", "Disp (sqrt)", "Cyl (log1p)", "Gear\u20134", "Gear\u20135", "Hp (log) \u00D7 Gear\u20134", "Hp (log) \u00D7 Gear\u20135")
  )
  # A variable's label, or a label for the whole term
  simple <- lm(mpg ~ log(hp), data = mtcars)
  expect_equal(apa_parameters(simple, labels = c(hp = "Horsepower"))$Variable[2], "Horsepower (log)")
  expect_equal(apa_parameters(simple, labels = c(`log(hp)` = "Log horsepower"))$Variable[2], "Log horsepower")
  # ANOVA tables name the raw term
  effects <- apa_anova(lm(mpg ~ log(hp) + sqrt(disp), data = mtcars))[[1]]
  expect_equal(effects[1:2], c("Hp (log)", "Disp (sqrt)"))
  expect_equal(
    apa_anova(lm(mpg ~ log(hp), data = mtcars), labels = c(`log(hp)` = "Log horsepower"))[[1]][1],
    "Log horsepower"
  )
  # Names that only end in a transform's name are not transforms
  expect_equal(variable_name_formatter("catalog(x)"), "Catalog (x)")
})

test_that("carets that are not around digits are kept", {
  tbl <- data.frame(Variable = c("Income^a^", "Age"), M = c(1.5, 2.5))
  expect_equal(apa_format_columns(tbl)$Variable, c("Income^a^", "Age"))
  expect_equal(
    variable_name_formatter(c("Income^a^", "w^t", "my_var^a^", "x^2", "x^2^")),
    c("Income^a^", "W^t", "My var^a^", "X^2^", "X^2^")
  )
})

test_that("names with operators are names of variables in tables of data", {
  d <- data.frame(`pre-test` = mtcars$mpg, test = mtcars$wt, check.names = FALSE)
  expect_match(apa_descriptives(d, labels = c(test = "Final exam"))$Variable[1], "^Pre-test")
})

test_that("labels are shown as they were given, in tables of one model and of several", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  given <- c(wt = "pH", hp = "log_HbA1c", cyl = "iPhone use")
  small <- lm(mpg ~ wt, data = mtcars)
  fit <- lm(mpg ~ wt + hp, data = mtcars)
  mixed <- lme4::lmer(mpg ~ wt + hp + (1 | cyl), data = mtcars)
  plain <- function(x) trimws(x, whitespace = "[\\h\\v]")
  shown <- function(tbl) {
    chunks <- flextable::information_data_chunk(apa_flextable(tbl))
    chunks$txt[chunks$.part == "body"]
  }
  tables <- list(
    apa_parameters(fit, labels = given),
    apa_parameters(list(small, fit), labels = given),
    apa_parameters(list(small, fit), labels = given, performance_parameters = NA),
    apa_parameters(list(small, fit), labels = given, performance_layout = "columns"),
    apa_parameters(list(A = list(small, fit), B = list(small, fit)), labels = given),
    apa_parameters(
      list(small, fit),
      labels = given, predictor_headings = list(Predictors = c("wt", "hp"))
    )
  )
  for (tbl in tables) {
    expect_true(all(c("pH", "log_HbA1c") %in% plain(tbl$Variable)))
    expect_true(all(c("pH", "log_HbA1c") %in% plain(shown(tbl))))
  }
  # Rows of fit statistics have their headers
  expect_true("*R*^2^" %in% plain(tables[[2]]$Variable))

  # A predictor has one row in tables of models of different kinds
  for (models in list(list(fit, mixed), list(A = list(small, fit), B = list(small, mixed)))) {
    tbl <- apa_parameters(models, models = "columns", labels = given)
    labels <- plain(tbl$Variable)
    expect_equal(sum(tolower(labels) == "ph"), 1)
    expect_true(all(c("pH", "log_HbA1c", "iPhone use") %in% labels))
    expect_false(anyDuplicated(labels[labels != "Constant"]) > 0)
  }
})
