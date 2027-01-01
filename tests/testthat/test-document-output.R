# What tables look like in Word, Typst, and LaTeX documents, and in journals

# Runs code as in a document rendered to a format
in_document <- function(to, code) {
  old <- knitr::opts_knit$get("rmarkdown.pandoc.to")
  on.exit(knitr::opts_knit$set(rmarkdown.pandoc.to = old))
  knitr::opts_knit$set(rmarkdown.pandoc.to = to)
  code
}

# Rows kept on ----
# the page of the next row

kept <- function(ft, part = "body") {
  unname(apply(ft[[part]]$styles$pars$keep_with_next$data, 1, all))
}

test_that("a table that fits on a page is kept whole in Word", {
  ft <- apa_flextable(head(mtcars[, 1:3], 4))
  expect_equal(kept(ft, "header"), TRUE)
  # The last row has nothing to stay with
  expect_equal(kept(ft), c(TRUE, TRUE, TRUE, FALSE))
  # but a note
  with_note <- apa_flextable(head(mtcars[, 1:3], 4), note = "A note.")
  expect_equal(kept(with_note), rep(TRUE, 4))
  old <- knitr::opts_current$get("apa-note")
  withr::defer(knitr::opts_current$set("apa-note" = old))
  knitr::opts_current$set("apa-note" = "A note.")
  expect_equal(kept(apa_flextable(head(mtcars[, 1:3], 4))), rep(TRUE, 4))
})

test_that("a table taller than a page keeps its headings with their rows in Word", {
  d <- data.frame(Group = rep(c("A", "B"), each = 15), x = 1:30, y = 1:30)
  ft <- apa_flextable(d, row_title_column = Group)
  # (Headings are in rows 1 and 17)
  expect_equal(which(kept(ft)), c(1, 17, 31))
  # More rows fit with single spacing
  expect_equal(sum(kept(apa_flextable(d, line_spacing = 1))), 29)
  expect_no_error(apa_flextable(d[0, ]))
})

test_that("a paragraph follows a table in Word documents made with Quarto", {
  old <- knitr::opts_knit$get("quarto.version")
  withr::defer(knitr::opts_knit$set(quarto.version = old))
  old_note <- knitr::opts_current$get("apa-note")
  withr::defer(knitr::opts_current$set("apa-note" = old_note))
  print_word <- function(x) paste(in_document("docx", as.character(knitr::knit_print(x))), collapse = "\n")
  after_table <- "</w:tbl><w:p><w:pPr>(<w:keepNext/>)?<w:spacing [^>]*/><w:rPr><w:sz w:val=\"2\"/></w:rPr></w:pPr></w:p>\\s*``````\\s*$"
  ft <- apa_flextable(head(mtcars[, 1:3], 2))

  # Not in other documents
  knitr::opts_knit$set(quarto.version = NULL)
  expect_match(print_word(ft), "</w:tbl>\\s*``````\\s*$")

  knitr::opts_knit$set(quarto.version = "1.11.10")
  expect_match(print_word(ft), after_table)
  expect_no_match(print_word(ft), "</w:tbl><w:p><w:pPr><w:keepNext/>", fixed = TRUE)
  # Tables printed without apa_flextable()
  expect_match(print_word(apa_cor(mtcars[, 1:3])), after_table)
  # The note stays with the table
  knitr::opts_current$set("apa-note" = "A note.")
  expect_match(print_word(ft), "</w:tbl><w:p><w:pPr><w:keepNext/>", fixed = TRUE)
})

test_that("only the end of the last table gets a paragraph, if it has none", {
  old <- knitr::opts_knit$get("quarto.version")
  withr::defer(knitr::opts_knit$set(quarto.version = old))
  knitr::opts_knit$set(quarto.version = "1.11.10")
  two <- end_word_table("<w:tbl>a</w:tbl>\n<w:tbl>b</w:tbl>\n")
  expect_match(two, "^<w:tbl>a</w:tbl>\n<w:tbl>b</w:tbl><w:p>.*</w:p>\n$")
  done <- "<w:tbl>a</w:tbl>\n<w:p>b</w:p>"
  expect_equal(end_word_table(done), done)
})

test_that("Quarto still ends a cell with a table in Word (end_word_table())", {
  # Checked with Quarto 1.11.10 (quarto-dev/quarto-cli#10587). When this
  # fails, see dev/priorities.md about when to remove the workaround (TEST-7)
  skip_on_cran()
  skip_if_not_installed("quarto")
  skip_if(is.null(quarto::quarto_path()), "Quarto is not installed")
  skip_if(quarto::quarto_version() < "1.11.10", "older Quarto")
  dir <- withr::local_tempdir()
  # (No R code, which makes it faster)
  writeLines(c(
    "---", "format: docx", "engine: markdown", "---", "",
    "::: {#tbl-a}", "", "```{=openxml}",
    "<w:tbl><w:tblPr/><w:tblGrid><w:gridCol/></w:tblGrid><w:tr><w:tc><w:p/></w:tc></w:tr></w:tbl>",
    "```", "", "A caption", ":::"
  ), file.path(dir, "t.qmd"))
  quarto::quarto_render(file.path(dir, "t.qmd"), quiet = TRUE)
  utils::unzip(file.path(dir, "t.docx"), "word/document.xml", exdir = dir)
  xml <- paste(readLines(file.path(dir, "word", "document.xml"), warn = FALSE), collapse = "")
  expect_match(xml, "</w:tbl>\\s*(<w:bookmarkEnd[^>]*>\\s*)*</w:tc>")
})

test_that("links in tables work in Word documents", {
  old <- knitr::opts_knit$get("quarto.version")
  withr::defer(knitr::opts_knit$set(quarto.version = old))
  knitr::opts_knit$set(quarto.version = NULL)
  ft <- data.frame(x = c("[A *b*](https://example.org/?a=1&b=2)", "c"), y = 1:2) |> apa_flextable()
  print_word <- function(x) paste(in_document("docx", as.character(knitr::knit_print(x))), collapse = "\n")
  # flextable's warning is not needed
  expect_no_warning(out <- print_word(ft))
  expect_match(out, "<w:fldSimple w:instr=\" HYPERLINK &quot;https://example.org/?a=1&amp;b=2&quot; \">", fixed = TRUE)
  expect_match(out, "</w:fldSimple>", fixed = TRUE)
  expect_no_match(out, "w:hyperlink|r:id")
  xml <- "<w:hyperlink r:id=\"u1\"><w:r>1</w:r></w:hyperlink><w:r/><w:hyperlink r:id=\"u2\"><w:r>2</w:r>\n</w:hyperlink>"
  expect_equal(
    link_word_fields(xml),
    "<w:fldSimple w:instr=\" HYPERLINK &quot;u1&quot; \"><w:r>1</w:r></w:fldSimple><w:r/><w:fldSimple w:instr=\" HYPERLINK &quot;u2&quot; \"><w:r>2</w:r>\n</w:fldSimple>"
  )
})

test_that("tables with images still give flextable's warning in Word", {
  skip_on_cran()
  image <- withr::local_tempfile(fileext = ".png")
  grDevices::png(image)
  grDevices::dev.off()
  ft <- apa_flextable(data.frame(x = c("a", "b"), y = 1:2)) |>
    flextable::mk_par(i = 1, j = 1, value = flextable::as_paragraph(flextable::as_image(image, width = 1, height = 1)))
  expect_warning(in_document("docx", knitr::knit_print(ft)), "images")
})

test_that("flextable still writes addresses where Word expects numbers (link_word_fields())", {
  # Checked with flextable 0.10.5. When this fails, remove the workaround
  # (TEST-7)
  skip_on_cran()
  ft <- flextable::flextable(data.frame(x = "a")) |>
    flextable::mk_par(value = flextable::as_paragraph(flextable::hyperlink_text("a", url = "https://example.org")))
  out <- suppressWarnings(in_document("docx", as.character(knitr::knit_print(ft))))
  expect_match(paste(out, collapse = ""), "r:id=\"https://example.org\"", fixed = TRUE)
})

test_that("notes are not divided between pages in Word", {
  ft <- apa_flextable(head(mtcars[, 1:3]), note = "A note.")
  expect_false(ft$properties$opts_word$split)
  expect_match(paste(in_document("docx", as.character(knitr::knit_print(ft))), collapse = ""), "<w:cantSplit/>", fixed = TRUE)
})

# Widths ----

test_that("columns have room for superscripts of the size that Word gives them", {
  d <- data.frame(x = "a", y = "1^\\*\\*\\*^")
  ft <- apa_flextable(d)
  chunks <- ft$body$content$data[[1, "y"]]
  expect_true("superscript" %in% chunks$vertical.align)
  resized <- resize_scripts(ft)$body$content$data[[1, "y"]]
  expect_false(any(resized$vertical.align %in% "superscript"))
  expect_equal(resized$font.size[chunks$vertical.align %in% "superscript"], 0.67 * 12)
  # flextable measures them at half the size
  expect_gt(needed_widths(ft)$natural[2], flextable::dim_pretty(ft)$widths[2])
})

test_that("stars fit in their columns in correlation tables", {
  star_room <- function(ft) {
    j <- grep("apa7starcolumn$", ft$col_keys)
    padding <- ft$body$styles$pars$padding.left$data + ft$body$styles$pars$padding.right$data
    min(ft$body$colwidths[j]) - max(padding[, ft$col_keys[j]]) / 72
  }
  # *** is 1.5 times as wide as its size in Times New Roman
  stars <- 1.5 * 0.65 * 12 / 72
  d <- mtcars[, 1:6]
  names(d) <- c("Openness", "Conscientiousness", "Extraversion", "Agreeableness", "Neuroticism", "Depression")
  d$Openness <- d$Openness * 5
  d$Conscientiousness <- d$Conscientiousness * 20
  skip_if_not(identical(systemfonts::font_info("Times New Roman")$family, "Times New Roman"), "Times New Roman is not installed")
  ft <- apa_flextable(apa_cor(d))
  expect_gt(star_room(ft), stars)
  expect_equal(sum(ft$body$colwidths), 6.5)
})

test_that("a crowded correlation table has less padding", {
  d <- mtcars[, 1:6]
  names(d) <- c("Openness", "Conscientiousness", "Extraversion", "Agreeableness", "Neuroticism", "Depression")
  padding <- function(ft) max(ft$body$styles$pars$padding.right$data[, "*M*"])
  expect_equal(padding(apa_flextable(apa_cor(d))), 3)
  crowded <- suppressWarnings(apa_flextable(apa_cor(d), table_width = .6))
  expect_equal(padding(crowded), 1)
})

test_that("numbers stay centered when columns are made narrower or wider", {
  padding <- function(ft, k) {
    unname(c(ft$body$styles$pars$padding.left$data[1, k], ft$body$styles$pars$padding.right$data[1, k]))
  }
  # Bounds with one and two digits, so that they are padded in any font
  fit <- lm(mpg ~ wt + disp, transform(mtcars, wt = wt / 10))
  ft <- apa_flextable(apa_parameters(fit, predictor_parameters = c("Coefficient", "CI", "p")))
  k <- grep("CI", ft$col_keys, value = TRUE)
  expect_contains(names(ft$apa7_padded_columns), k)
  # Unchanged widths
  expect_identical(recenter_padded_columns(ft)$body, ft$body)

  block <- ft$apa7_padded_columns[[k]]$block_width
  # Room for the numbers and a little more, in inches
  room <- (block + 10) / 72
  narrow <- recenter_padded_columns(flextable::width(ft, j = k, width = room))
  expect_gt(sum(padding(ft, k)) + block, room * 72)
  expect_lte(sum(padding(narrow, k)) + block, room * 72)
  expect_gt(padding(recenter_padded_columns(flextable::width(ft, j = k, width = 4)), k)[1], padding(ft, k)[1])
  # Not less than the padding of other cells
  expect_equal(padding(recenter_padded_columns(flextable::width(ft, j = k, width = .2)), k), c(3, 3))
  # Padding set by the user, and tables with fewer columns
  own <- flextable::padding(ft, j = k, padding.left = 20, part = "body") |> flextable::width(j = k, width = room)
  expect_equal(padding(recenter_padded_columns(own), k)[1], 20)
  expect_no_error(recenter_padded_columns(flextable::delete_columns(ft, k)))

  # When it is printed
  print_word <- function(x) paste(in_document("docx", as.character(knitr::knit_print(x))), collapse = "\n")
  expect_equal(print_word(flextable::width(ft, j = k, width = room)), print_word(narrow))
})

test_that("numbers are centered in a table without labels", {
  alignment <- function(x) unname(apa_flextable(x)$body$styles$pars$text.align$data[1, 1])
  expect_equal(alignment(apa_performance(lm(mpg ~ wt, mtcars))), "center")
  expect_equal(alignment(data.frame(`*n*` = "1,234", p = "<.001", check.names = FALSE)), "center")
  # Labels
  expect_equal(alignment(data.frame(Model = "Model 1", k = 2)), "left")
  expect_equal(alignment(data.frame(Year = 2019:2020, k = 1:2)), "left")
})

# Typst ----

test_that("superscripts and subscripts are made smaller only once in Typst", {
  small <- '#super[#text(style: "italic", size: 7.2pt, fill: rgb("000000"))[2]]'
  full <- '#super[#text(style: "italic", size: 12pt, fill: rgb("000000"))[2]]'
  expect_equal(fix_typst_scripts(small, 12), full)
  expect_equal(fix_typst_scripts(sub("super", "sub", small), 12), sub("super", "sub", full))
  # Sizes that are right, and other text, are unchanged
  other <- c(full, "#text(size: 7.2pt)[2]")
  expect_equal(fix_typst_scripts(other, c(12, 10)), other)

  skip_on_cran()
  ft <- data.frame(x = "*R*^2^~a~", y = 1) |> apa_flextable()
  out <- paste(in_document("typst", knitr::knit_print(ft)), collapse = "\n")
  expect_match(out, "#super\\[#text\\([^)]*size: 12pt")
  expect_match(out, "#sub\\[#text\\([^)]*size: 12pt")
  expect_no_match(out, "7.2pt", fixed = TRUE)
})

test_that("padding stays with its number in Typst", {
  expect_equal(join_typst_padding("[\u2007\u200a8.54, \u200a15.29]"), "[\u2007\u200a\u20608.54, \u200a\u206015.29]")
  expect_equal(join_typst_padding("8.54\u200a"), "8.54\u200a")
})

# LaTeX ----

test_that("notes write R-hat as math in LaTeX", {
  note <- "All *R\u0302* \u2264 1.01."
  expect_equal(latex_hats(note), note)
  expect_equal(in_document("latex", latex_hats(note)), "All $\\hat{R}$ \u2264 1.01.")
})

# Journal mode ----

test_that("tables have the size of the text in apaquarto's journal mode", {
  skip_if_not_installed("jsonlite")
  withr::defer(apa7_defaults(reset = TRUE))
  render <- function(mode) {
    info <- withr::local_tempfile(fileext = ".json")
    jsonlite::write_json(list(format = list(metadata = list(documentmode = mode))), info, auto_unbox = TRUE)
    withr::local_envvar(QUARTO_EXECUTE_INFO = info)
    withr::local_options(knitr.in.progress = TRUE)
    flextable_font_sizes(apa_flextable(head(mtcars[, 1:3]), note = "A note."))
  }
  expect_equal(render("jou"), 10)
  expect_equal(render("man"), 12)
  apa7_defaults(font_size = 11)
  expect_equal(render("jou"), 11)
})

# Short expressions ----

test_that("short expressions in cells stay on one line", {
  d <- data.frame(Variable = c("Model 1", "Mean inter-item *r*", "Scale mean (*k* = 5)", "Two words"), y = 1:4)
  names(d)[2] <- "high (*n* = 23)"
  ft <- apa_flextable(d)
  expect_equal(
    cell_texts(ft, "body", "Variable"),
    c("Model\u00a01", "Mean inter-item\u00a0r", "Scale mean (k\u00a0=\u00a05)", "Two words")
  )
  expect_equal(cell_texts(ft, "header", names(d)[2]), "high (n\u00a0=\u00a023)")
})

# Headings and labels ----

grouped <- function() {
  x <- tibble::tibble(
    Variable = c("A heading that is much longer than the labels", "\u2003First", "\u2003\u2003Second", "Other heading", "\u2003Third"),
    M = c("", "1.0", "2.0", "", "3.0"),
    SD = c("", "1.5", "2.5", "", "3.5")
  )
  attr(x, "no_format_columns") <- "Variable"
  apa7:::as_apa7_tbl(x)
}

test_that("labels are indented with padding, and headings go across the table", {
  ft <- apa_flextable(grouped())
  expect_equal(unname(ft$body$styles$pars$padding.left$data[, 1]), c(3, 15, 27, 3, 15))
  text <- apa7:::cell_texts(ft, "body", "Variable")
  expect_false(any(grepl("\u2003", text)))
  expect_equal(ft$body$spans$rows[, 1], c(3, 1, 1, 3, 1))
  # The heading does not widen its column
  expect_lt(apa7:::needed_widths(ft)$natural[1], 1.2)
})

test_that("headings stay with the next row in LaTeX and Typst", {
  old <- knitr::opts_knit$get("out.format")
  withr::defer(knitr::opts_knit$set(out.format = old))
  knitr::opts_knit$set(out.format = "latex")
  # (flextable warns about fonts and pdflatex)
  latex <- in_document("latex", suppressWarnings(as.character(knitr::knit_print(apa_flextable(grouped())))))
  # The note comes after the rows, which flextable writes first
  noted <- in_document("latex", suppressWarnings(as.character(knitr::knit_print(apa_flextable(grouped(), note = "A note.")))))
  knitr::opts_knit$set(out.format = "typst")
  after_head <- strsplit(sub("^.*\\\\endhead", "", noted), "\\\\\\\\(?=[\\s]|\\\\nopagebreak)", perl = TRUE)[[1]]
  n <- nrow(grouped()) # (Its next-to-last row is a heading)
  expect_equal(which(startsWith(after_head, "\\nopagebreak")), c(2, n, n + 1))
  expect_match(after_head[n + 1], "^\\\\nopagebreak\\s*\\\\apasevenline\\{0.5pt\\}\\{000000\\}\\{[0-9]+\\}.*Note")
  expect_no_match(noted, "endlastfoot")
  rows <- strsplit(sub("^.*\\\\endhead", "", latex), "\\\\\\\\(?=[\\s]|\\\\nopagebreak)", perl = TRUE)[[1]]
  expect_equal(which(startsWith(rows, "\\nopagebreak")), c(2, 5))

  typst <- in_document("typst", as.character(knitr::knit_print(apa_flextable(grouped()))))
  expect_equal(lengths(gregexpr("table.header(level: 2, repeat: false", typst, fixed = TRUE)), 2)
  # Parentheses and brackets are balanced
  count <- \(x) lengths(regmatches(typst, gregexpr(x, typst, fixed = TRUE)))
  expect_equal(count("("), count(")"))
  # Other tables are as flextable writes them
  plain <- in_document("typst", as.character(knitr::knit_print(apa_flextable(head(mtcars[1:3])))))
  expect_no_match(plain, "level: 2")
})

test_that("flextable still writes the note before the rows in LaTeX (keep_latex_headings())", {
  # Checked with flextable 0.10.5. When this fails, change how the note is
  # found (TEST-7)
  skip_on_cran()
  old <- knitr::opts_knit$get("out.format")
  withr::defer(knitr::opts_knit$set(out.format = old))
  knitr::opts_knit$set(out.format = "latex")
  ft <- flextable::flextable(data.frame(x = "Cell")) |> flextable::add_footer_lines("Foot")
  out <- in_document("latex", suppressWarnings(as.character(knitr::knit_print(ft))))
  expect_match(out, "(?s)endhead.*Foot.*endlastfoot.*Cell", perl = TRUE)
})

test_that("tables that fit on a page are kept whole in LaTeX and Typst", {
  old <- knitr::opts_knit$get("out.format")
  withr::defer(knitr::opts_knit$set(out.format = old))
  printed <- function(ft, to) {
    knitr::opts_knit$set(out.format = to)
    in_document(to, suppressWarnings(as.character(knitr::knit_print(ft))))
  }
  ft <- apa_flextable(head(mtcars[1:3]), note = "A note.")
  latex <- printed(ft, "latex")
  # 7 rows, the line of the note, and 4 lines for the caption
  expect_match(latex, "\\ifdim\\dimexpr7\\dimexpr\\arraystretch\\baselineskip\\relax+5\\baselineskip\\relax<\\textheight", fixed = TRUE)
  typst <- printed(ft, "typst")
  expect_match(typst, "#layout(size => { let body = [\n#table(", fixed = TRUE)
  expect_match(typst, "\n)\n]\nblock(breakable: measure(", fixed = TRUE)
  # The note is a row that cannot be divided
  expect_no_match(typst, "table.footer")
  expect_match(typst, "table.cell(breakable: false, ", fixed = TRUE)
  count <- \(x) lengths(regmatches(typst, gregexpr(x, typst, fixed = TRUE)))
  expect_equal(count("("), count(")"))
  expect_equal(count("["), count("]"))
})

test_that("tables give no warnings about settings for Word in LaTeX and Typst (drop_word_settings())", {
  old <- knitr::opts_knit$get("out.format")
  withr::defer(knitr::opts_knit$set(out.format = old))
  # (flextable, from version 0.10.6, warns about what a format cannot show)
  left_out <- function(ft, to) {
    knitr::opts_knit$set(out.format = to)
    found <- character()
    withCallingHandlers(
      in_document(to, knitr::knit_print(ft)),
      warning = \(w) {
        found <<- c(found, conditionMessage(w))
        rlang::cnd_muffle(w)
      }
    )
    grep("Left out", found, value = TRUE)
  }
  tall <- apa_flextable(data.frame(Item = c("`code`", 2:60), n = 1), note = "A note.")
  styled <- apa_style(flextable::flextable(data.frame(x = "a")))
  for (to in c("latex", "typst")) {
    expect_equal(left_out(tall, to), character())
    expect_equal(left_out(styled, to), character())
  }

  # In Word, the rows are still kept together
  kept <- unlist(kept_rows(tall))
  expect_true(any(kept))
  dropped <- in_document("typst", drop_word_settings(tall))
  expect_false(any(unlist(kept_rows(dropped))))
  # So are rows that the user keeps together
  own <- flextable::keep_with_next(tall, i = 10, value = TRUE)
  expect_equal(kept_rows(in_document("typst", drop_word_settings(own))), kept_rows(own))
})

test_that("headings and notes are kept in LaTeX when the user keeps rows together", {
  old <- knitr::opts_knit$get("out.format")
  withr::defer(knitr::opts_knit$set(out.format = old))
  knitr::opts_knit$set(out.format = "latex")
  ft <- flextable::keep_with_next(apa_flextable(grouped(), note = "A note."), i = 1, value = TRUE)
  ft <- flextable::keep_with_next(ft, i = 3, value = FALSE)
  out <- in_document("latex", suppressWarnings(as.character(knitr::knit_print(ft))))
  expect_no_match(out, "endlastfoot")
  # Rows that end with `\\*` (flextable 0.10.6)
  table <- "\\begin{longtable}{l}\n\\endhead\nNote \\\\\n\\endlastfoot\na \\\\*\nb \\\\\n\\ascline{0.5pt}{000000}{1-1}\n\\end{longtable}"
  two <- apa_flextable(data.frame(x = c("a", "b")), note = "Note")
  expect_match(keep_latex_headings(table, two), "(?s)a .*nopagebreak.*b .*nopagebreak.*apasevenline.*Note", perl = TRUE)
})

test_that("rows have the same height in Typst as in Word", {
  padding <- \(ft) ft$body$styles$pars$padding.top$data[1, 1]
  word <- in_document("docx", padding(apa_flextable(head(mtcars[1:3]))))
  typst <- in_document("typst", padding(apa_flextable(head(mtcars[1:3]))))
  expect_equal(2 * typst + 12 * typst_line_height(), 2 * word + 12 * 1.15)
})

test_that("lines of tables are counted", {
  ft <- apa_flextable(data.frame(x = c("a", strrep("word ", 60)), n = 1:2))
  lines <- table_lines(ft)
  expect_equal(lines$rows, 3)
  expect_gt(lines$wrapped, 1)
  expect_equal(lines$note, 0)
  expect_equal(table_lines(apa_flextable(head(mtcars[1:3]), note = strrep("word ", 60)))$note, 4)
  expect_equal(table_lines(apa_flextable(head(mtcars[1:3])))$wrapped, 0)
})

test_that("the padding that centers numbers is not counted as their width", {
  ft <- apa_flextable(apa_parameters(lm(mpg ~ wt * am, mtcars)))
  expect_contains(names(ft$apa7_padded_columns), "*B*")
  expect_equal(table_lines(ft)$wrapped, 0)
  natural <- needed_widths(ft)$natural
  expect_lt(max(natural - ft$body$colwidths), 0)
  # The same as before the numbers were centered
  plain <- ft
  plain$body$styles$pars$padding.left$data[] <- 3
  plain$body$styles$pars$padding.right$data[] <- 3
  numbers <- match("*B*", ft$col_keys)
  expect_equal(natural[numbers], flextable::dim_pretty(plain)$widths[numbers])
  # Padding set by the user is
  own <- flextable::padding(ft, j = "*B*", padding.left = 40, part = "body")
  expect_gt(needed_widths(own)$natural[numbers], natural[numbers] + 0.4)
  # Numbers in a column that is too narrow for them are counted as wrapped
  expect_gt(table_lines(flextable::width(ft, j = "*B*", width = 0.25))$wrapped, 0)
})

test_that("a tall table with a caption gives a warning in Typst", {
  old <- knitr::opts_current$get("label")
  withr::defer(knitr::opts_current$set(label = old))
  knitr::opts_current$set(label = "tbl-tall")
  tall <- apa_flextable(data.frame(Item = seq_len(60), n = 1))
  expect_warning(in_document("typst", knitr::knit_print(tall)), "taller than a page")
  expect_no_warning(in_document("typst", knitr::knit_print(apa_flextable(head(mtcars[1:3])))))
  knitr::opts_current$set(label = "tall")
  expect_no_warning(in_document("typst", knitr::knit_print(tall)))
})

test_that("a table without rows gives no warning in Typst", {
  old <- knitr::opts_current$get("tbl-cap")
  withr::defer(knitr::opts_current$set("tbl-cap" = old))
  knitr::opts_current$set("tbl-cap" = "Empty")
  ft <- apa_flextable(data.frame(Variable = character(0), M = numeric(0)))
  expect_no_warning(in_document("typst", knitr::knit_print(ft)))
})

test_that("the rule that divides figures is found in an .Rmd file that knitr calls .qmd", {
  folder <- withr::local_tempdir()
  local_mocked_bindings(current_input = function(dir = FALSE) file.path(folder, "doc.qmd"), .package = "knitr")
  rule <- "#show figure: set block(breakable: true)"
  expect_false(typst_figures_divided())
  # What Quarto writes from the document does not count
  writeLines(rule, file.path(folder, "doc.typ"))
  expect_false(typst_figures_divided())
  for (file in c("doc.Rmd", "doc.rmarkdown", "doc.qmd")) {
    writeLines(rule, file.path(folder, file))
    expect_true(typst_figures_divided())
    unlink(file.path(folder, file))
  }
  # A document that exists is the one that is read
  writeLines("No rule", file.path(folder, "doc.qmd"))
  writeLines(rule, file.path(folder, "doc.Rmd"))
  expect_false(typst_figures_divided())
})

test_that("notes have room above them in Typst", {
  top <- function(ft) unique(as.vector(ft$footer$styles$pars$padding.top$data))
  expect_equal(top(apa_flextable(head(mtcars[1:3]), note = "A note.")), 2)
  expect_equal(in_document("typst", top(apa_flextable(head(mtcars[1:3]), note = "A note."))), if (typst_line_height() < 1) 6 else 2)
})

test_that("words are hyphenated in Typst only in tables that are too wide", {
  d <- data.frame(Conscientiousness = 1234.5, Responsibility = 1234.5)
  typst <- \(width) {
    ft <- suppressWarnings(apa_flextable(d, table_width = c(inches = width)))
    as.character(knitr::knit_print(ft))
  }
  old <- knitr::opts_knit$get("out.format")
  withr::defer(knitr::opts_knit$set(out.format = old))
  knitr::opts_knit$set(out.format = "typst")
  expect_match(in_document("typst", typst(1.5)), "hyphenate: true", fixed = TRUE)
  expect_no_match(in_document("typst", typst(5)), "hyphenate")
})

test_that("the rows of .pdf tables follow the font size and line spacing", {
  stretch <- \(...) apa_flextable(head(mtcars[1:3]), ...)$properties$opts_pdf$arraystretch
  expect_equal(stretch(), 1.5)
  expect_equal(stretch(font_size = 9), 1.125)
  expect_lt(stretch(line_spacing = 1), 1)
})

test_that("long text is left-aligned", {
  d <- data.frame(Item = c("a", "b"), Text = c("This is a long sentence about an item", "Short"), n = 1:2)
  align <- apa_flextable(d)$body$styles$pars$text.align$data[1, ]
  expect_equal(unname(align), c("left", "left", "center"))
})

test_that("a limit in scientific notation leaves no gaps in other intervals", {
  x <- apa7:::ci_md(c("1.20", "10.30", "7.26 \u00D710^\u22124^", ""), c("2.00", "15.10", "0.50", ""), c(FALSE, FALSE, FALSE, TRUE))
  expect_equal(x[3:4], c("[7.26 \u00D710^\u22124^, 0.50]", ""))
  expect_equal(x[1:2], apa7:::ci_md(apa7:::align_chr(c("1.20", "10.30")), apa7:::align_chr(c("2.00", "15.10"))))
})
