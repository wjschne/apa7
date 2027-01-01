make_study <- function(n) {
  data.frame(
    id = seq_len(n),
    cond = rep(c("Control", "Treatment"), length.out = n),
    trust = round(sin(seq_len(n)) + rep(c(0, .4), length.out = n), 2),
    warmth = round(cos(seq_len(n) * 1.7), 2)
  )
}
studies <- list(`Study 1` = make_study(40), `Study 2` = make_study(60), `Study 3` = make_study(30))
plain_cells <- function(x) gsub("[\\h\\v]", "", x, perl = TRUE)

test_that("the same tests in several studies are the tests of each study", {
  tbl <- apa_htest(studies, trust + warmth ~ cond)
  expect_s3_class(tbl, "apa7_tbl")
  expect_equal(plain_cells(tbl$Variable), plain_cells(rep(c("Study 1", "Trust", "Warmth"), 3) |> replace(c(4, 7), c("Study 2", "Study 3"))))
  expect_identical(colnames(tbl), colnames(apa_htest(studies[[1]], trust + warmth ~ cond)))
  for (i in 1:3) {
    alone <- apa_htest(studies[[i]], trust + warmth ~ cond)
    rows <- (i - 1) * 3 + 2:3
    for (column in colnames(tbl)[-1]) {
      expect_equal(plain_cells(tbl[[column]][rows]), plain_cells(alone[[column]]))
    }
  }
  note <- plain_cells(apa_note(tbl))
  expect_match(note, "*N*=40(Study1),60(Study2),and30(Study3).", fixed = TRUE)
  expect_no_match(apa_note(tbl, exclude = "n"), "Study 1", fixed = TRUE)
  expect_match(apa_text(tbl, c("Study 2", "warmth")), "^\\*t\\*")
  expect_error(apa_text(tbl, "warmth"), "names 3 results")
})

test_that("each study has a row if there is one outcome", {
  tbl <- apa_htest(studies, trust ~ cond, starred = "t")
  expect_equal(tbl$Study, names(studies))
  expect_match(plain_cells(apa_note(tbl)), "TheoutcomeisTrust.", fixed = TRUE)
  expect_equal(
    apa_text(tbl, "Study 3"),
    apa_text(apa_htest(studies[[3]], trust ~ cond))
  )
  # Studies without a name are named by their position
  expect_equal(apa_htest(unname(studies), trust ~ cond)$Study, names(studies))
})

test_that("an outcome that a study does not have is left out of it, with a message", {
  absent <- studies
  absent[[2]]$warmth <- NULL
  expect_message(
    tbl <- apa_htest(absent, trust + warmth ~ cond, equivalence = list(trust = .5, warmth = .4)),
    "\"Study 2\" has no \"warmth\""
  )
  expect_equal(nrow(tbl), 8)
  # cbind() joins outcomes, as + does
  expect_message(
    joined <- apa_htest(absent, cbind(trust, warmth) ~ cond, equivalence = list(trust = .5, warmth = .4)),
    "\"Study 2\" has no \"warmth\""
  )
  expect_equal(joined, tbl)
  expect_match(plain_cells(apa_note(tbl)), "0.5forTrust.*0.4forWarmth")
  expect_message(
    pairs <- apa_htest(absent, Pair(trust, id) + Pair(warmth, id) ~ 1),
    "\"Study 2\" has no \"warmth vs. id\""
  )
  expect_true("First_*M*" %in% colnames(pairs))
  expect_error(apa_htest(absent, warmth ~ cond), "\"Study 2\" has no column \"warmth\"")
  expect_error(apa_htest(absent, trust + zzz ~ cond), "no column \"zzz\"")
})

test_that("the groups are the same, and in the same order, in every study", {
  other <- studies
  other[[2]]$cond <- factor(other[[2]]$cond, levels = c("Treatment", "Control"))
  expect_equal(apa_htest(other, trust ~ cond), apa_htest(studies, trust ~ cond))
  other[[2]]$cond <- ifelse(other[[2]]$cond == "Control", "A", "B")
  expect_error(apa_htest(other, trust ~ cond), "must be the same in every study")
  # Without their descriptive statistics, tests of several groups can have
  # different groups
  expect_error(apa_htest(other, trust ~ cond, test = "kruskal"), "descriptives = FALSE")
  expect_equal(nrow(apa_htest(other, trust ~ cond, test = "kruskal", descriptives = FALSE)), 3)
})

test_that("other tests work in several studies", {
  skip_on_cran()
  tbl <- apa_htest(studies, trust + warmth ~ id, test = "cor")
  expect_equal(plain_cells(tbl[["*r*"]][8:9]), plain_cells(apa_htest(studies[[3]], trust + warmth ~ id, test = "cor")[["*r*"]]))
  tbl <- apa_htest(studies, trust ~ 1, mu = .1)
  expect_equal(tbl$Study, names(studies))
  expect_s3_class(apa_flextable(apa_htest(studies, trust + warmth ~ cond, test = "wilcoxon", exact = FALSE), note = TRUE), "flextable")
  long <- lapply(studies, \(d) data.frame(id = rep(d$id, 2), time = rep(1:2, each = nrow(d)), y = c(d$trust, d$warmth + .003)))
  tbl <- apa_htest(long, y ~ time | id, test = "friedman")
  expect_match(plain_cells(apa_note(tbl)), "*N*=40(Study1),60(Study2)", fixed = TRUE)
})

test_that("mistakes in tests of several studies are explained", {
  err <- expect_error(apa_htest(studies), "one two-sided formula")
  expect_match(rlang::call_name(err$call), "^apa_htest")
  expect_error(apa_htest(studies, list(t = trust ~ cond)), "one two-sided formula")
  expect_error(apa_htest(studies, trust ~ cond, ci = 95), "between 0 and 1")
  expect_error(apa_htest(stats::setNames(studies, c("A", "A", "B")), trust ~ cond), "needs its own name")
  studies[[2]]$trust <- 1
  err <- expect_error(apa_htest(studies, trust ~ cond), "The tests of \"Study 2\"")
  expect_match(rlang::call_name(err$call), "^apa_htest")
  # A table of one data frame is made after an error
  expect_equal(nrow(apa_htest(studies[[1]], trust ~ cond)), 1)
})

test_that("odds ratios compare the same categories in every study", {
  d <- data.frame(
    g = factor(rep(c("ctl", "trt"), each = 40)),
    pass = factor(rep(c("no", "yes", "no", "yes"), c(30, 10, 15, 25)))
  )
  other_groups <- transform(d, g = factor(g, levels = c("trt", "ctl")))
  other_outcome <- transform(d, pass = factor(pass, levels = c("yes", "no")))
  run <- \(..., f = pass ~ g, effect_size = "oddsratio") {
    apa_htest(list(...), f, test = "fisher", effect_size = effect_size)
  }
  tbl <- run(A = d, B = other_groups, C = other_outcome)
  expect_equal(plain_cells(tbl$`*OR*`), rep("5.00", 3))
  expect_length(unique(plain_cells(tbl$`95% CI`)), 1)
  # The order is that of the first study
  expect_equal(plain_cells(run(A = other_outcome, B = d)$`*OR*`), rep("0.20", 2))
  tbl <- run(A = d, B = other_outcome, f = factor(pass) ~ relevel(g, "trt"))
  expect_equal(plain_cells(tbl$`*OR*`), rep("0.20", 2))

  renamed <- d
  levels(renamed$pass)[1] <- "never"
  expect_error(run(A = d, B = renamed), "categories of `pass` must be the same.*\"B\" has \"never\"")
  expect_no_error(run(A = d, B = renamed, effect_size = "phi"))
})
