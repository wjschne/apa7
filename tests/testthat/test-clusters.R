# Cluster analysis (apa_clusters) ----

skip_if_not_installed("parameters")

cluster_data <- function() {
  na.omit(psych::bfi[1:500, c("A2", "C2", "E3", "N1", "O1")])
}

test_that("cluster tables show each cluster's means, with its size in the header", {
  d <- cluster_data()
  set.seed(1)
  fit <- parameters::cluster_analysis(d, n = 3, method = "kmeans")
  tbl <- apa_clusters(fit)
  sizes <- as.data.frame(fit)$n_Obs
  expect_equal(
    colnames(tbl),
    c("Variable", paste0("Cluster ", 1:3, " (*n* = ", sizes, ")"))
  )
  expect_equal(tbl$Variable, c("A2", "C2", "E3", "N1", "O1"))
  num <- function(x) as.numeric(sub("−", "-", gsub("[\\h\\v]", "", x, perl = TRUE)))
  expect_equal(num(tbl[[2]]), round(unlist(as.data.frame(fit)[1, colnames(d)]), 2), ignore_attr = TRUE)
})

test_that("the note gives the scale, method, R2, and N", {
  d <- cluster_data()
  set.seed(1)
  fit <- parameters::cluster_analysis(d, n = 3, method = "kmeans")
  note <- gsub("[\\h]", " ", apa_note(apa_clusters(fit)), perl = TRUE)
  expect_match(note, "standardized variables (*z* scores)", fixed = TRUE)
  expect_match(note, "*k*-means clustering (*k* = 3)", fixed = TRUE)
  r2 <- attr(fit, "Sum_Squares_Between") / attr(fit, "Sum_Squares_Total")
  expect_match(note, paste0("(*R*^2^ = ", sub("^0", "", sprintf("%.2f", r2)), ")"), fixed = TRUE)
  expect_match(note, paste0("*N* = ", nrow(d), "."), fixed = TRUE)

  ward <- parameters::cluster_analysis(d, n = 3, method = "hclust", hclust_method = "ward.D2", standardize = FALSE)
  ward_note <- apa_note(apa_clusters(ward))
  expect_match(ward_note, "hierarchical clustering (Ward's method), with the tree cut into 3 clusters", fixed = TRUE)
  expect_match(ward_note, "Values are the means of each cluster.", fixed = TRUE)
  expect_no_match(ward_note, "*z* scores", fixed = TRUE)
})

test_that("cluster names, labels, and kmeans models work, and bad input gives clear errors", {
  d <- cluster_data()
  set.seed(1)
  fit <- parameters::cluster_analysis(d, n = 3, method = "kmeans")
  named <- apa_clusters(fit, cluster_names = c("A", "B", "C"), labels = c(N1 = "Get angry easily"))
  expect_match(colnames(named)[2], "^A \\(\\*n\\* = ")
  expect_true("Get angry easily" %in% named$Variable)
  expect_error(apa_clusters(fit, cluster_names = c("A", "B")), "length 2")
  expect_error(apa_clusters(d), "parameters::cluster_analysis")

  km <- stats::kmeans(scale(d), 3)
  from_kmeans <- apa_clusters(parameters::model_parameters(km))
  expect_equal(ncol(from_kmeans), 4)
  expect_match(apa_note(from_kmeans), "*k*-means clustering", fixed = TRUE)
})

test_that("digits and format_variable_names apply, and names must be character", {
  d <- cluster_data()
  names(d)[1] <- "agree_two"
  set.seed(1)
  fit <- parameters::cluster_analysis(d, n = 3, method = "kmeans")
  expect_equal(apa_clusters(fit)$Variable[1], "Agree two")
  expect_equal(apa_clusters(fit, format_variable_names = FALSE)$Variable[1], "agree_two")
  expect_match(trimws(apa_clusters(fit, digits = 3)[[2]][1]), "\\.[0-9]{3}$")
  expect_error(apa_clusters(fit, cluster_names = 1:3), "character vector of 3 names")
})
