# Tables that need more width than the page has

scores <- data.frame(
  group = rep(c("Men", "Women"), each = 40),
  short = 25 + sin(1:80) * 5,
  long = 610 + cos(1:80) * 115
)
crowded <- function() {
  apa_htest(
    scores,
    cbind(short, long) ~ group,
    labels = c(short = "Composite score", long = "Quantitative reasoning score")
  )
}

test_that("columns are not narrower than their numbers and words", {
  ft <- apa_flextable(crowded(), table_width = 1)
  w <- ft$body$colwidths
  expect_equal(sum(w), 6.5, tolerance = 1e-6)
  # The widest number of each column, with the padding of its cell. Intervals
  # are whole, too.
  d <- as.data.frame(crowded())
  w <- stats::setNames(w[!grepl("^apa7breakcolumn", ft$col_keys)], names(d))
  for (column in names(d)[-1]) {
    text <- gsub("[^-\u2212<.,0-9 \\[\\]]", "", d[[column]])
    text <- if (grepl("CI", column)) text else trimws(text)
    needed <- max(systemfonts::string_width(text, family = "Times New Roman", size = 12, res = 72)) / 72
    expect_gt(w[[column]], needed + 6 / 72)
  }
})

test_that("words give up their width before intervals, and intervals before numbers", {
  natural <- c(3, 1, 0.5)
  least <- list(whole = c(1, 1, 0.5), broken = c(1, 0.6, 0.5))
  expect_equal(shrink_widths(natural, least, 3, slack = 0), c(1.5, 1, 0.5))
  expect_equal(sum(shrink_widths(natural, least, 2.3, slack = 0)), 2.3)
  expect_equal(shrink_widths(natural, least, 2.3, slack = 0)[3], 0.5)
  # Not even the longest words fit
  expect_equal(shrink_widths(natural, least, 1.05, slack = 0), c(0.5, 0.3, 0.25))
  # In other units, too
  ft <- apa_flextable(crowded(), pretty_widths = FALSE)
  expect_equal(
    pretty_widths(ft, min_width = 0.127, table_width = c(cm = 16.51), unit = "cm")$body$colwidths,
    pretty_widths(ft, table_width = c(inches = 6.5))$body$colwidths,
    tolerance = 1e-6
  )
})

test_that("tables that fit are stretched in proportion to their contents", {
  ft <- flextable::flextable(data.frame(a = "one two", b = "1.00"))
  natural <- flextable::dim_pretty(ft)$widths
  expect_equal(unname(pretty_widths(ft, table_width = c(inches = 6))$body$colwidths), natural * 6 / sum(natural))
})

test_that("crowded correlation tables keep their numbers whole", {
  d <- as.data.frame(lapply(1:9, \(i) 100 * sin(1:60 * i)))
  names(d) <- paste("Long name of the variable", 1:9)
  ft <- apa_flextable(apa_cor(d), table_width = 1)
  w <- ft$body$colwidths
  expect_equal(sum(w), 6.5, tolerance = 1e-6)
  is_r <- grepl("^[1-9]$", ft$col_keys)
  expect_length(unique(round(w[is_r], 6)), 1)
  expect_true(all(w[is_r] > (systemfonts::string_width("\u2212.00", family = "Times New Roman", size = 12, res = 72) + 3) / 72))
})

test_that("PDF tables have no space outside their columns", {
  expect_equal(apa_flextable(crowded())$properties$opts_pdf$tabcolsep, 0)
})

test_that("browsers keep numbers and intervals on one line, but not words", {
  html <- \(ft) as.character(flextable::htmltools_value(ft))
  ft <- apa_flextable(crowded())
  # All columns but the first, which has words
  k <- length(ft$col_keys)
  expect_match(html(ft), "nth-last-child(1)", fixed = TRUE)
  expect_match(html(ft), paste0("nth-last-child(", k - 1, ")"), fixed = TRUE)
  expect_no_match(html(ft), paste0("nth-last-child(", k, ")"), fixed = TRUE)
  expect_match(html(ft), 'class=.[^>]*apa7-nowrap-1-')
  # Once, if the widths are set again
  expect_identical(pretty_widths(ft)$properties$opts_html, ft$properties$opts_html)
  words <- flextable::flextable(data.frame(a = "one two", b = "three 4"))
  expect_no_match(html(pretty_widths(words)), "nowrap", fixed = TRUE)
  # Styles of the user are kept
  styled <- flextable::set_table_properties(ft, opts_html = list(extra_css = "td{color:red;}"))
  expect_match(pretty_widths(styled)$properties$opts_html$extra_css, "color:red.*nowrap")
})
