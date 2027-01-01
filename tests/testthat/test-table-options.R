# Arguments of the main table functions that other tests do not cover (TEST-1)

d <- data.frame(Term = c("A", "B"), `Group 1_*M*` = c("1.20", "2.30"), `Group 2_*M*` = c("3.40", "4.50"), check.names = FALSE)
cell <- function(ft, part = "body", i = 1, j = 1) paste(ft[[part]]$content$data[[i, j]]$txt, collapse = "")
text_style <- function(ft, what, part = "body") ft[[part]]$styles$text[[what]]$data
par_style <- function(ft, what, part = "body") ft[[part]]$styles$pars[[what]]$data
cell_style <- function(ft, what, part = "body") ft[[part]]$styles$cells[[what]]$data

test_that("t_with_df = FALSE keeps a df column", {
  fit <- lm(mpg ~ wt, mtcars)
  expect_true("*t*(30)" %in% colnames(apa_parameters(fit)))
  x <- apa_parameters(fit, t_with_df = FALSE)
  expect_true(all(c("*t*", "*df*") %in% colnames(x)))
  expect_equal(trimws(x[["*df*"]]), c("30", "30"))
  # Lists of models always have one
  expect_true("*df*" %in% colnames(apa_parameters(list(fit, lm(mpg ~ hp, mtcars)), t_with_df = TRUE)))
})

test_that("residual_label names the error rows of ANOVA tables", {
  fit <- lm(mpg ~ wt + hp, mtcars)
  expect_equal(utils::tail(apa_anova(fit)[[1]], 1), "Error")
  expect_equal(utils::tail(apa_anova(fit, residual_label = "Residual")[[1]], 1), "Residual")
  x <- apa_anova(aov(yield ~ N + Error(block), npk), residual_label = "Within")
  expect_equal(sum(grepl("Within$", x[[1]])), 2)
  expect_false(any(grepl("Error", x[[1]])))
})

test_that("significance_note = FALSE leaves out the star note of apa_cor()", {
  expect_match(apa_note(apa_cor(mtcars[1:3])), "*p*", fixed = TRUE)
  expect_no_match(apa_note(apa_cor(mtcars[1:3], significance_note = FALSE)), "*p*", fixed = TRUE)
})

test_that("max_digits limits the decimals of p-values", {
  expect_equal(apa_p(.0123, max_digits = 2), ".01")
  expect_equal(apa_p(.0012, max_digits = 4), ".0012")
  expect_equal(apa_p(.00004, max_digits = 4), "<.0001")
})

test_that("format_separated_headers = FALSE formats only whole names", {
  x <- tibble::tibble(a_p = .03)
  expect_equal(colnames(apa_format_columns(x)), "a_*p*")
  expect_equal(colnames(apa_format_columns(x, format_separated_headers = FALSE)), "a_p")
})

test_that("spanners and the columns between them can be turned off", {
  skip_on_cran()
  ft <- apa_flextable(d)
  expect_equal(flextable::nrow_part(ft, "header"), 2)
  expect_equal(sum(grepl("breakcolumn", ft$col_keys)), 1)
  expect_false(any(grepl("breakcolumn", apa_flextable(d, add_breaks_between_spanners = FALSE)$col_keys)))
  ft <- apa_flextable(d, separate_headers = FALSE)
  expect_equal(flextable::nrow_part(ft, "header"), 1)
  expect_equal(flextable::nrow_part(apa_style(flextable::flextable(d)), "header"), 2)
  expect_equal(flextable::nrow_part(apa_style(flextable::flextable(d), separate_headers = FALSE), "header"), 1)
  expect_equal(apa_flextable(d, col_keys = c("Term", "Group 1_*M*"))$col_keys, c("Term", "Group 1_*M*"))
})

test_that("row titles have a prefix, separator, and border", {
  skip_on_cran()
  g <- data.frame(Set = rep(c("One", "Two"), each = 3), Term = letters[1:6], Value = 1:6 + .5)
  ft <- apa_flextable(
    g,
    row_title_column = "Set", row_title_prefix = "Set", row_title_sep = ": ",
    row_title_border = list(color = "red", style = "solid", width = 2), left_column_padding = 33
  )
  expect_match(cell(ft), "Set: One", fixed = TRUE)
  # (The first title is under the rule of the header)
  expect_true(all(cell_style(ft, "border.color.top")[5, ] == "red"))
  expect_true(all(cell_style(ft, "border.width.top")[5, ] == 2))
  expect_true(33 %in% par_style(ft, "padding.left")[, 1])
})

test_that("colors, borders, padding, and alignment reach the flextable", {
  skip_on_cran()
  for (f in list(apa_flextable, \(x, ...) apa_style(flextable::flextable(x), ...))) {
    ft <- f(d, text_color = "navy", border_color = "gray40", border_width = 2, horizontal_padding = 7, table_align = "right")
    expect_true(all(text_style(ft, "color") == "navy"))
    expect_true(all(cell_style(ft, "border.color.bottom")[2, ] == "gray40"))
    expect_true(all(cell_style(ft, "border.width.bottom")[2, ] == 2))
    expect_true(all(par_style(ft, "padding.right") == 7))
    expect_equal(ft$properties$align, "right")
  }
  # Without the style
  expect_equal(cell(apa_flextable(d), "header", i = 2, j = 2), "M")
  expect_equal(cell(apa_flextable(d, apa_style = FALSE), "header", i = 2, j = 2), "*M*")
})

test_that("markdown can be left as it is, by part or by column", {
  skip_on_cran()
  m <- data.frame(Term = "*a*", Other = "*b*", check.names = FALSE)
  names(m) <- c("*T*", "*O*")
  for (f in list(\(x, ...) apa_flextable(x, auto_format_columns = FALSE, ...), \(x, ...) apa_style(flextable::flextable(x), ...))) {
    ft <- f(m)
    expect_equal(c(cell(ft), cell(ft, "header")), c("a", "T"))
    ft <- f(m, markdown_body = FALSE)
    expect_equal(c(cell(ft), cell(ft, "header")), c("*a*", "T"))
    ft <- f(m, markdown_header = FALSE)
    expect_equal(c(cell(ft), cell(ft, "header")), c("a", "*T*"))
    ft <- f(m, no_markdown_columns = "*T*", no_markdown_columns_header = "*O*")
    expect_equal(c(cell(ft), cell(ft, j = 2)), c("*a*", "b"))
    expect_equal(c(cell(ft, "header"), cell(ft, "header", j = 2)), c("T", "*O*"))
  }
})

test_that("columns are formatted and fitted only if asked", {
  skip_on_cran()
  p <- data.frame(Term = "a", p = .0312)
  expect_equal(cell(apa_flextable(p), "header", j = 2), "p")
  expect_equal(trimws(cell(apa_flextable(p), j = 2)), ".03")
  expect_match(cell(apa_flextable(p, auto_format_columns = FALSE), j = 2), "0.03", fixed = TRUE)
  ft <- apa_flextable(p, pretty_widths = FALSE, cwidth = 1.7, cheight = .4)
  expect_equal(unname(ft$body$colwidths), c(1.7, 1.7))
  expect_equal(unname(ft$body$rowheights), .4)
})

test_that("apa_performance_comparison() labels the variables in its note", {
  skip_if_not_installed("lme4")
  skip_on_cran()
  s <- lme4::sleepstudy
  names(s)[3] <- "subject_id"
  m <- list(lme4::lmer(Reaction ~ 1 + (1 | subject_id), s), lme4::lmer(Reaction ~ Days + (1 | subject_id), s))
  label <- c(subject_id = "Person")
  expect_match(apa_note(apa_performance_comparison(m)), "(Subject id: 18", fixed = TRUE)
  expect_match(apa_note(apa_performance_comparison(m, labels = label)), "(Person: 18", fixed = TRUE)
  expect_match(apa_note(apa_performance_comparison(list(A = m, B = m), labels = label)), "(Person: 18", fixed = TRUE)
  # The call's labels win over those of the column formats
  other <- column_formats(labels = c(subject_id = "Other"))
  expect_match(apa_note(apa_performance_comparison(m, column_formats = other)), "(Other: 18", fixed = TRUE)
  expect_match(apa_note(apa_performance_comparison(m, column_formats = other, labels = label)), "(Person: 18", fixed = TRUE)
  expect_error(apa_performance_comparison(m, labels = "Person"), "labels")
  # The variable's own label
  attr(s$subject_id, "label") <- "Participant"
  m <- list(lme4::lmer(Reaction ~ 1 + (1 | subject_id), s), lme4::lmer(Reaction ~ Days + (1 | subject_id), s))
  expect_match(apa_note(apa_performance_comparison(m)), "(Participant: 18", fixed = TRUE)
})

test_that("whole numbers too large for integers, and infinite ones, are shown", {
  ft <- apa_flextable(data.frame(Country = c("World", "India"), Population = c(8.1e9, 1.44e9), Ratio = c(2, Inf)))
  expect_equal(apa7:::cell_texts(ft, "body", "Population"), c("8,100,000,000", "1,440,000,000"))
  expect_equal(apa7:::cell_texts(ft, "body", "Ratio"), c("2", "Inf"))
})

test_that("rows under row titles are left-aligned, whatever the first column is called", {
  d <- data.frame(Group = c("A", "A"), Item = c("a", "b"), M = c(1.5, 2.5))
  for (align in c("left", "center")) {
    ft <- apa_flextable(d, row_title_column = Group, row_title_align = align)
    expect_equal(unname(ft$body$styles$pars$text.align$data[, "Item"]), c(align, "left", "left"))
  }
})
