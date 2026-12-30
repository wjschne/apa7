# Cluster profile table

Makes an APA-style table of the profiles of the clusters found by a
cluster analysis: for each variable (in rows), the mean of each cluster
(in columns), with each cluster's size in its header.

## Usage

``` r
apa_clusters(
  fit,
  cluster_names = NULL,
  order_by = NULL,
  digits = 2,
  format_variable_names = TRUE,
  labels = NULL
)
```

## Arguments

- fit:

  the output of
  [`parameters::cluster_analysis()`](https://easystats.github.io/parameters/reference/cluster_analysis.html),
  or of
  [`parameters::model_parameters()`](https://easystats.github.io/parameters/reference/model_parameters.html)
  for a [`stats::kmeans()`](https://rdrr.io/r/stats/kmeans.html) or
  [`cluster::pam()`](https://rdrr.io/pkg/cluster/man/pam.html) model

- cluster_names:

  names for the clusters, in the order of the table's columns (e.g.,
  `c("Resilient", "Overcontrolled", "Undercontrolled")`). If `NULL`
  (default), the clusters are numbered ("Cluster 1", "Cluster 2", ...).
  Give `order_by`, too, because the numbers are arbitrary (see **Order
  of the clusters**).

- order_by:

  order of the clusters' columns: the name of one of the variables, to
  put the cluster with the lowest mean on it first, or `"n"` to put the
  largest cluster first. If `NULL` (default), the clusters are in the
  order of their numbers.

- digits:

  number of decimal places (unaffected by `apa7_defaults(accuracy = )`)

- format_variable_names:

  if `TRUE` (default), code-like variable names are formatted with the
  `Variable` column format (e.g., `self_esteem` becomes "Self esteem")

- labels:

  named character vector of variable labels, named by the variables
  (e.g., `c(N1 = "Get angry easily")`), used as written. They are added
  to the default labels set with
  [`apa7_defaults()`](https://wjschne.github.io/apa7/reference/apa7_defaults.md)
  (`labels`), and replace them for the variables they name.

## Value

`apa7_tbl` (tibble)

## Details

[`parameters::cluster_analysis()`](https://easystats.github.io/parameters/reference/cluster_analysis.html)
standardizes the variables by default, so the cluster means are *z*
scores: how far each cluster is above or below the mean of the whole
sample, in standard deviations.
[`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
says so when the variables were standardized, names the clustering
method (e.g., *k*-means, hierarchical clustering with its linkage, or
partitioning around medoids), gives the proportion of the total variance
that the clusters account for (*R*^2^, the between-cluster sum of
squares divided by the total sum of squares), and gives *N*.

The number of clusters is chosen before the analysis; see
[`parameters::n_clusters()`](https://easystats.github.io/parameters/reference/n_clusters.html)
for methods that suggest it.

## Order of the clusters

Most clustering methods number the clusters arbitrarily. The same
clusters can have other numbers after a change in the data or in the
random seed, and `cluster_names` would then name the wrong ones.
`order_by` puts the clusters in an order that means something, and
`cluster_names` follow that order. Without `cluster_names`, the clusters
keep the numbers of `fit` (e.g., "Cluster 3" can come first).

## Examples

``` r
# Personality profiles from five Big Five items
d <- na.omit(psych::bfi[1:500, c("A2", "C2", "E3", "N1", "O1")])
set.seed(1)
fit <- parameters::cluster_analysis(d, n = 3, method = "kmeans")
tbl <- apa_clusters(fit)
tbl
#> # A tibble: 5 × 4
#>   Variable `Cluster 1 (*n* = 123)` Cluster 2 (*n* = 200…¹ Cluster 3 (*n* = 164…²
#>   <chr>    <chr>                   <chr>                  <chr>                 
#> 1 A2       0.30                     0.34                  −0.65                 
#> 2 C2       0.32                     0.27                  −0.57                 
#> 3 E3       0.48                     0.39                  −0.84                 
#> 4 N1       1.12                    −0.79                   0.12                 
#> 5 O1       0.40                     0.38                  −0.76                 
#> # ℹ abbreviated names: ¹​`Cluster 2 (*n* = 200)`, ²​`Cluster 3 (*n* = 164)`
apa_note(tbl)
#> [1] "Values are the means of each cluster on the standardized variables (*z* scores). Clusters were found by *k*-means clustering (*k* = 3). The clusters account for 32% of the total variance (*R*^2^ = .32). *N* = 487."

# Names, from the lowest to the highest mean of N1 (gets angry easily)
apa_clusters(
  fit,
  cluster_names = c("Calm", "Average", "Irritable"),
  order_by = "N1"
)
#> # A tibble: 5 × 4
#>   Variable `Calm (*n* = 200)` `Average (*n* = 164)` `Irritable (*n* = 123)`
#>   <chr>    <chr>              <chr>                 <chr>                  
#> 1 A2        0.34              −0.65                 0.30                   
#> 2 C2        0.27              −0.57                 0.32                   
#> 3 E3        0.39              −0.84                 0.48                   
#> 4 N1       −0.79               0.12                 1.12                   
#> 5 O1        0.38              −0.76                 0.40                   
```
