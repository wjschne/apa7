# Two samples in one correlation table, one in each triangle

v <- c("age", "ACT", "SATV", "SATQ")
men <- psych::sat.act[psych::sat.act$gender == 1, v]
women <- psych::sat.act[psych::sat.act$gender == 2, v]
plain <- function(x) gsub("\u00a0|&nbsp;", " ", as.character(x))
numbers <- as.character(1:4)
stars_of <- function(x) x[endsWith(names(x), "apa7starcolumn")]

test_that("the second sample is above the diagonal", {
  skip_on_cran()
  x <- apa_cor(list(Men = men, Women = women))
  expect_s3_class(x, "apa7_tbl")
  a <- as.matrix(as.data.frame(apa_cor(men))[numbers])
  b <- as.matrix(as.data.frame(apa_cor(women))[numbers])
  cells <- as.matrix(as.data.frame(x)[numbers])
  expect_equal(cells[lower.tri(cells)], a[lower.tri(a)])
  expect_equal(t(cells)[lower.tri(cells)], b[lower.tri(b)])
  expect_equal(unname(diag(cells)), rep("\u2014", 4))
  # Independently of apa_cor()
  r <- cor(women, use = "pairwise.complete.obs")
  shown <- as.numeric(gsub("\u2212", "-", trimws(cells[upper.tri(cells)])))
  expect_equal(shown, round(r[upper.tri(r)], 2))
  # The stars go with their correlations
  s <- as.matrix(as.data.frame(stars_of(x)))
  sa <- as.matrix(as.data.frame(stars_of(apa_cor(men))))
  sb <- as.matrix(as.data.frame(stars_of(apa_cor(women))))
  expect_equal(s[lower.tri(s)], sa[lower.tri(sa)])
  expect_equal(t(s)[lower.tri(s)], sb[lower.tri(sb)])
  # Summaries of each sample
  expect_equal(x[["Women_*M*"]], apa_cor(women)[["*M*"]])
  expect_equal(x[["Men_*SD*"]], apa_cor(men)[["*SD*"]])
})

test_that("the note says which triangle is which", {
  note <- plain(apa_note(apa_cor(list(Men = na.omit(men), Women = women))))
  expect_match(note, "Correlations for Men (*n* = 245) are below the diagonal, and correlations for Women (*n* = 442\u2013453) are above it.", fixed = TRUE)
  # Only the stars in the table: men have * and ***, and women only ***
  expect_match(note, ".05.", fixed = TRUE)
  expect_no_match(note, "\\.01\\.")
  expect_match(note, ".001.", fixed = TRUE)
  # Kinds of correlations, and not samples
  x <- apa_cor(
    list(`Zero-order` = men, Partial = correlation::correlation(men, partial = TRUE, p_adjust = "none")),
    summary_functions = NULL
  )
  note <- plain(apa_note(x))
  expect_match(note, "Zero-order correlations (*n* = 245\u2013247) are below the diagonal, and Partial correlations", fixed = TRUE)
  expect_match(note, "Partial: Values are partial Pearson correlations", fixed = TRUE)
  # Said once when it is true of both
  note <- plain(apa_note(apa_cor(list(Men = men, Women = women), method = "spearman")))
  expect_equal(lengths(regmatches(note, gregexpr("Spearman", note))), 1)
})

test_that("variables in another order are matched by name", {
  expect_equal(
    apa_cor(list(Men = men, Women = women[c(3, 1, 4, 2)])),
    apa_cor(list(Men = men, Women = women)),
    ignore_attr = TRUE
  )
})

test_that("tables of two samples can be bold, or have fewer star columns", {
  x <- apa_cor(list(Men = men, Women = women), bold_significant = TRUE)
  expect_length(stars_of(x), 0)
  expect_match(x[["3"]][2], "**.53**", fixed = TRUE)
  expect_match(plain(apa_note(x)), "are **bolded**", fixed = TRUE)
  x <- apa_cor(list(Men = men[1:3], Women = women[1:3]), keep_empty_star_columns = FALSE)
  # (Age has a significant correlation only in one triangle)
  expect_length(stars_of(x), 3)
  x <- apa_cor(list(a = women[c("age", "SATV")], b = women[c("age", "SATV")]), keep_empty_star_columns = FALSE)
  expect_length(stars_of(x), 0)
})

test_that("apa_text() needs the name of the sample", {
  x <- apa_cor(list(Men = men, Women = women))
  expect_equal(apa_text(x, c("Women", "SATV", "ACT")), apa_text(apa_cor(women), c("ACT", "SATV")))
  expect_equal(apa_text(x, c("Men", "SATV", "ACT")), apa_text(apa_cor(men), c("ACT", "SATV")))
  expect_error(apa_text(x, c("ACT", "SATV")), "name of a sample")
  expect_error(apa_text(x), "name of a sample")
  expect_error(apa_text(x, c("Men", "ACT", "zzz")), "no variable named")
  # With two variables, the sample is enough
  two <- apa_cor(list(Men = men[2:3], Women = women[2:3]))
  expect_equal(apa_text(two, "Women"), apa_text(x, c("Women", "ACT", "SATV")))
})

test_that("tables of two samples have a header for every column", {
  skip_on_cran()
  d <- list(first_sample = men, Women = women)
  names(d$first_sample)[1] <- names(d$Women)[1] <- "my_age"
  ft <- apa_flextable(apa_cor(d), note = TRUE)
  header <- ft$header$content$data
  text <- vapply(header[1, ], \(x) paste(x$txt, collapse = ""), character(1))
  expect_equal(unname(text[["apa7listcolumn"]]), "Variable")
  expect_true("first sample" %in% text)
  expect_equal(flextable::nrow_part(ft, "header"), 2)
})

test_that("unusable samples give errors", {
  expect_error(apa_cor(list(men, women, 1:3)), "two or more data frames")
  expect_error(apa_cor(list(men)), "two or more data frames")
  expect_error(apa_cor(list(men, women[1:3])), "Only \"Sample 1\" has \"SATQ\"")
  expect_error(apa_cor(list(A = men, A = women)), "needs its own name")
  expect_error(apa_cor(list(men, women), reliability = c(ACT = .8)), "two samples")
  expect_error(apa_cor(list(men, women), note = "x"), "apa_flextable")
  # A list of variables is still one sample
  expect_equal(apa_cor(as.list(men)), apa_cor(men), ignore_attr = TRUE)
})

test_that("the note mentions bold only if a correlation is bold", {
  d <- mtcars[1:5, c("mpg", "wt", "hp")]
  # (The p-values on the diagonal are 0)
  x <- apa_cor(d, alpha = 1e-8, bold_significant = TRUE)
  expect_no_match(paste(apa_note(x), ""), "bolded")
  expect_match(apa_note(apa_cor(mtcars[1:3], bold_significant = TRUE)), "are **bolded**", fixed = TRUE)
  # The same for each triangle of two samples
  x <- apa_cor(list(A = d, B = d), alpha = 1e-8, bold_significant = TRUE)
  expect_no_match(apa_note(x), "bolded")
  expect_match(apa_note(apa_cor(list(A = d, B = mtcars[c("mpg", "wt", "hp")]), alpha = 1e-4, bold_significant = TRUE)), "bolded")
})

# Three or more samples ----

three <- split(iris[1:4], iris$Species)
names(three) <- paste("Study", 1:3)
three[[2]] <- three[[2]][c(3, 1, 2, 4)]
three[[3]]$Sepal.Width[1:5] <- NA
squeeze <- function(x) gsub("[\\h\\v]", "", x, perl = TRUE)

test_that("each of three or more samples has a matrix of its own", {
  tbl <- apa_cor(three)
  expect_s3_class(tbl, "apa7_tbl")
  expect_equal(nrow(tbl), 15)
  expect_equal(
    tbl$apa7listcolumn[c(1, 6, 11)],
    c("**Study 1** (*n* = 50)", "**Study 2** (*n* = 50)", "**Study 3** (*n* = 45\u201350)")
  )
  for (i in 1:3) {
    alone <- apa_cor(three[[i]][names(three[[1]])])
    expect_equal(colnames(tbl), colnames(alone) |> sub(pattern = "^(Sepal|Petal).*apa7", replacement = "apa7") |>
      (\(x) replace(x, startsWith(x, "apa7star"), paste0(1:4, "apa7starcolumn")))())
    for (j in seq_along(alone)) {
      expect_equal(squeeze(tbl[[j]][(i - 1) * 5 + 2:5]), squeeze(alone[[j]]))
    }
  }
  expect_match(squeeze(apa_note(tbl)), ".05.", fixed = TRUE)
  expect_equal(
    apa_text(tbl, c("Study 2", "Sepal.Length", "Petal.Width")),
    apa_text(apa_cor(three[[2]]), c("Sepal.Length", "Petal.Width"))
  )
  expect_error(apa_text(tbl, c("Sepal.Length", "Petal.Width")), "name of a sample")
  expect_named(attr(tbl, "cortest"), names(three))
})

test_that("correlations of three samples without stars line up", {
  tbl <- apa_cor(three, bold_significant = TRUE, labels = c(Sepal.Length = "Sepals"))
  expect_equal(tbl$Variable[c(2, 7, 12)], rep("Sepals", 3))
  expect_match(apa_note(tbl), "bolded")
  expect_false(any(grepl("starcolumn", colnames(tbl))))
  cells <- gsub("**", "", tbl[["1"]][c(3:5, 8:10, 13:15)], fixed = TRUE)
  expect_length(unique(regexpr(".", cells, fixed = TRUE)), 1)
})

test_that("p-values are adjusted, and empty columns of stars dropped, over the samples", {
  tbl <- apa_cor(three, p_adjust = "holm", keep_empty_star_columns = FALSE, summary_functions = NULL)
  # (No column can have stars on or above the diagonal)
  expect_false("4apa7starcolumn" %in% colnames(tbl))
  alone <- apa_cor(three[[3]], p_adjust = "holm", summary_functions = NULL)
  expect_equal(tbl[["1apa7starcolumn"]][12:15], alone[["Sepal.Lengthapa7starcolumn"]])
  expect_match(apa_note(tbl), "Holm")
})

test_that("three samples can be different kinds of correlations", {
  tbl <- apa_cor(list(
    A = three[[1]],
    B = correlation::correlation(three[[2]], method = "kendall", p_adjust = "none"),
    C = three[[3]]
  ))
  expect_match(squeeze(apa_note(tbl)), "B:ValuesareKendall")
})

test_that("the heading of each sample goes across the table", {
  ft <- apa_flextable(apa_cor(three), note = TRUE)
  expect_equal(unname(ft$body$spans$rows[1, 1]), length(ft$col_keys))
  expect_equal(unname(ft$body$spans$rows[2, 1]), 1)
  # (Bold, not asterisks)
  heading <- ft$body$content$data[[1, "apa7listcolumn"]]
  expect_match(paste(heading$txt, collapse = ""), "^Study 1 \\(n")
  expect_true(heading$bold[1])
  expect_s3_class(apa_flextable(apa_cor(three), table_width = 0), "flextable")
})

test_that("mistakes with three samples are explained", {
  different <- three
  different[[3]]$Petal.Width <- NULL
  expect_error(apa_cor(different), "\"Study 1\" has \"Petal.Width\", and \"Study 3\" does not")
  expect_error(apa_cor(three, reliability = c(Sepal.Length = .8)), "several samples")
  expect_error(apa_cor(three, columns = "Petal.Width"), "several samples")
  expect_error(apa_cor(three, by = "x"), "one data frame")
  expect_error(apa_cor(three, show_ci = TRUE), "two sets of variables")
})

test_that("names of samples that start like a list or a quotation are shown whole", {
  skip_on_cran()
  ft <- apa_flextable(apa_cor(list("> 65" = mtcars[1:3], "(a) Low" = mtcars[1:3], Mid = mtcars[1:3])))
  text <- cell_texts(ft, "body", ft$col_keys[1])
  expect_match(text, "^> 65", all = FALSE)
  expect_match(text, "^[(]a[)] Low", all = FALSE)
})
