# Cluster analysis tables ----

#' Cluster profile table
#'
#' Makes an APA-style table of the profiles of the clusters found by a
#' cluster analysis: for each variable (in rows), the mean of each cluster (in
#' columns), with each cluster's size in its header.
#'
#' @param fit the output of [parameters::cluster_analysis()], or of
#'   [parameters::model_parameters()] for a [stats::kmeans()] or
#'   [cluster::pam()] model
#' @param cluster_names names for the clusters, in the order of the table's
#'   columns (e.g., `c("Resilient", "Overcontrolled", "Undercontrolled")`).
#'   If `NULL` (default), the clusters are numbered ("Cluster 1", "Cluster
#'   2", ...). Give `order_by`, too, because the numbers are arbitrary (see
#'   **Order of the clusters**).
#' @param order_by order of the clusters' columns: the name of one of the
#'   variables, to put the cluster with the lowest mean on it first, or `"n"`
#'   to put the largest cluster first. If `NULL` (default), the clusters are in
#'   the order of their numbers.
#' @param digits number of decimal places (unaffected by
#'   `apa7_defaults(accuracy = )`)
#' @param format_variable_names if `TRUE` (default), code-like variable names
#'   are formatted with the `Variable` column format (e.g., `self_esteem`
#'   becomes "Self esteem")
#' @param labels named character vector of variable labels, named by the
#'   variables (e.g., `c(N1 = "Get angry easily")`), used as written. They
#'   are added to the default labels set with [apa7_defaults()] (`labels`),
#'   and replace them for the variables they name.
#'
#' @details
#' [parameters::cluster_analysis()] standardizes the variables by default, so
#' the cluster means are *z* scores: how far each cluster is above or below
#' the mean of the whole sample, in standard deviations. [apa_note()] says so
#' when the variables were standardized, names the clustering method (e.g.,
#' *k*-means, hierarchical clustering with its linkage, or partitioning
#' around medoids), gives the proportion of the total variance that the
#' clusters account for (*R*^2^, the between-cluster sum of squares divided
#' by the total sum of squares), and gives *N*.
#'
#' The number of clusters is chosen before the analysis; see
#' [parameters::n_clusters()] for methods that suggest it.
#'
#' @section Order of the clusters:
#' Most clustering methods number the clusters arbitrarily. The same clusters
#' can have other numbers after a change in the data or in the random seed, and
#' `cluster_names` would then name the wrong ones. `order_by` puts the clusters
#' in an order that means something, and `cluster_names` follow that order.
#' Without `cluster_names`, the clusters keep the numbers of `fit` (e.g.,
#' "Cluster 3" can come first).
#'
#' @returns `apa7_tbl` (tibble)
#' @export
#' @examples
#' # Personality profiles from five Big Five items
#' d <- na.omit(psych::bfi[1:500, c("A2", "C2", "E3", "N1", "O1")])
#' set.seed(1)
#' fit <- parameters::cluster_analysis(d, n = 3, method = "kmeans")
#' tbl <- apa_clusters(fit)
#' tbl
#' apa_note(tbl)
#'
#' # Names, from the lowest to the highest mean of N1 (gets angry easily)
#' apa_clusters(
#'   fit,
#'   cluster_names = c("Calm", "Average", "Irritable"),
#'   order_by = "N1"
#' )
apa_clusters <- function(
  fit,
  cluster_names = NULL,
  order_by = NULL,
  digits = 2,
  format_variable_names = TRUE,
  labels = NULL
) {
  if (!inherits(fit, "parameters_clusters")) {
    cli::cli_abort(c(
      "{.arg fit} must be the output of {.fn parameters::cluster_analysis}, not {.obj_type_friendly {fit}}.",
      i = "For a {.fn stats::kmeans} model, use {.code parameters::model_parameters(fit)}."
    ))
  }
  d <- as.data.frame(fit)
  meta <- c("Cluster", "n_Obs", "Sum_Squares")
  variables <- setdiff(colnames(d), meta)
  k <- nrow(d)
  if (!is.null(cluster_names) && (!is.character(cluster_names) || length(cluster_names) != k)) {
    cli::cli_abort(
      "{.arg cluster_names} must be a character vector of {k} name{?s}, one for each cluster, not {.obj_type_friendly {cluster_names}} of length {length(cluster_names)}."
    )
  }
  if (!is.null(order_by)) {
    if (!is.character(order_by) || length(order_by) != 1 || !(order_by %in% c("n", variables))) {
      cli::cli_abort(c(
        "{.arg order_by} must be {.val n} or the name of one of the variables.",
        i = "The variables are {.val {variables}}."
      ))
    }
    if (order_by == "n" && is.null(d$n_Obs)) {
      cli::cli_abort("{.arg fit} does not have the sizes of the clusters, so {.arg order_by} cannot be {.val n}.")
    }
    d <- d[if (order_by == "n") order(-d$n_Obs) else order(d[[order_by]]), , drop = FALSE]
  }
  names_shown <- cluster_names %||% paste("Cluster", d$Cluster)
  n <- d$n_Obs

  data <- attr(fit, "data", exact = TRUE)
  labels <- resolve_labels(labels, data = data)
  out <- tibble::tibble(Variable = display_names(variables, labels, format_variable_names))
  for (i in seq_len(k)) {
    header <- if (is.null(n)) names_shown[i] else paste0(names_shown[i], " (*n* = ", n[i], ")")
    values <- vapply(variables, \(v) d[[v]][i], numeric(1))
    out[[header]] <- align_chr(values, accuracy = .1^digits)
  }

  attr(out, "apa_note") <- clusters_note_record(fit, k, n, data)
  attr(out, "no_format_columns") <- "Variable"
  as_apa7_tbl(labels_formatted(out))
}

# Note records and sentences of cluster tables ----

#' What the note of a cluster profile table needs (RET-2)
#' @keywords internal
#' @noRd
clusters_note_record <- function(fit, k, n, data) {
  model <- attr(fit, "model", exact = TRUE)
  method <- attr(fit, "method", exact = TRUE) %||%
    if (inherits(model, "kmeans")) "kmeans" else if (inherits(model, "hclust")) "hclust" else if (inherits(model, "pam")) "pam"
  # R2: the between-cluster sum of squares over the total
  between <- attr(fit, "Sum_Squares_Between", exact = TRUE)
  total <- attr(fit, "Sum_Squares_Total", exact = TRUE)
  r2 <- if (length(between) == 1 && length(total) == 1 && total > 0) between / total else NA_real_
  numeric_data <- if (is.data.frame(data)) data[vapply(data, is.numeric, logical(1))] else NULL
  standardized <- if (!is.null(numeric_data) && ncol(numeric_data) > 0) {
    all(abs(colMeans(numeric_data, na.rm = TRUE)) < 1e-6) &&
      all(abs(vapply(numeric_data, stats::sd, numeric(1), na.rm = TRUE) - 1) < 1e-6)
  } else {
    NA
  }
  note_record(
    "clusters",
    method = method,
    linkage = if (inherits(model, "hclust")) model$method,
    k = k,
    n = if (!is.null(n)) sum(n),
    r2 = r2,
    standardized = standardized
  )
}

#' Note sentences of a cluster profile table
#' @keywords internal
#' @noRd
clusters_note_sentences <- function(record) {
  values <- if (isTRUE(record$standardized)) {
    "Values are the means of each cluster on the standardized variables (*z* scores)."
  } else {
    "Values are the means of each cluster."
  }
  method <- switch(
    record$method %||% "",
    kmeans = paste0("Clusters were found by *k*-means clustering (*k* = ", record$k, ")."),
    hclust = paste0(
      "Clusters were found by hierarchical clustering",
      if (!is.null(record$linkage)) {
        if (startsWith(record$linkage, "ward")) " (Ward's method)" else paste0(" (", record$linkage, " linkage)")
      },
      ", with the tree cut into ", record$k, " clusters."
    ),
    pam = paste0("Clusters were found by partitioning around medoids (*k* = ", record$k, ")."),
    if (nzchar(record$method %||% "")) {
      paste0("Clusters were found by ", record$method, " clustering (", record$k, " clusters).")
    }
  )
  r2 <- if (is.finite(record$r2)) {
    paste0(
      "The clusters account for ", round(100 * record$r2), "% of the total variance (*R*^2^ = ",
      sub("^0", "", formatC(record$r2, digits = 2, format = "f")), ")."
    )
  }
  c(values, method, r2, if (!is.null(record$n)) n_sentence(record$n))
}
