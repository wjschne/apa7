

<!-- README.md is generated from README.qmd. Please edit that file -->

# apa7

<!-- badges: start -->

[![CRAN
status](https://www.r-pkg.org/badges/version/apa7)](https://CRAN.R-project.org/package=apa7)
[![Lifecycle:
stable](https://img.shields.io/badge/lifecycle-stable-brightgreen.svg)](https://lifecycle.r-lib.org/articles/stages.html#stable)
[![apa7 status
badge](https://wjschne.r-universe.dev/apa7/badges/version)](https://wjschne.r-universe.dev/apa7)
<!-- badges: end -->

The apa7 package generates publication-ready tables in [APA
style](https://apastyle.apa.org/). Pass a fitted model or a data frame
to an `apa_*` function, and you get a table with APA-style numbers,
headers, and borders. Most tables also come with a written note that
explains abbreviations, tests, and stars.

## Installation

Install the released version from CRAN:

``` r
install.packages("apa7")
```

Or install the development version from r-universe:

``` r
install.packages("apa7", repos = "https://wjschne.r-universe.dev")
```

## Example data

The examples use a study by Garcia et al. (2010), which comes with the
psych package. Participants read about a woman who was denied a
promotion because of sex discrimination. In the experiment, the vignette
was altered such that she protested individually, protested on behalf of
women collectively, or did not protest at all. Participants then rated
how much they liked her. Their perceptions of how pervasive sexism is
were also measured.

``` r
library(apa7)

d <- psych::Garcia
d$protest <- factor(d$protest, levels = 0:2,
                    labels = c("None", "Individual", "Collective"))
```

## Regression

Fit a model as usual, and pass it to `apa_parameters`.
`apa_flextable(note = TRUE)` creates the table and adds the note.

``` r
lm(liking ~ protest + sexism, data = d) |>
  apa_parameters() |>
  apa_flextable(note = TRUE)
```

<img src="man/figures/README-regression-1.png" style="width:100.0%"
alt="A regression table in APA style with a note below it." />

## ANOVA

``` r
aov(liking ~ protest, data = d) |>
  apa_anova()
```

<img src="man/figures/README-anova-1.png" style="width:100.0%"
alt="A one-way ANOVA table in APA style." />

## Descriptive statistics by group

``` r
apa_descriptives(d, c(liking, anger, sexism), by = protest)
```

<img src="man/figures/README-descriptives-1.png" style="width:100.0%"
alt="A table of means and standard deviations for each protest condition." />

## Correlations

``` r
d |>
  dplyr::select(Anger = anger, Liking = liking,
                `Response Appropriateness` = respappr,
                `Perceived Sexism` = sexism) |>
  apa_cor() |>
  apa_flextable(note = TRUE)
```

<img src="man/figures/README-correlations-1.png" style="width:100.0%"
alt="A correlation matrix in APA style, with significant correlations starred." />

## Reliability

Internal consistency of the Big Five scales in the psych package’s `bfi`
data, with reverse-keyed items:

``` r
apa_reliability(
  psych::bfi,
  scales = list(
    Agreeableness = A1:A5,
    Conscientiousness = C1:C5,
    Extraversion = E1:E5,
    Neuroticism = N1:N5,
    Openness = O1:O5
  ),
  reverse = c(A1, C4, C5, E1, E2, O2, O5),
  level = "scales"
) |> 
  apa_flextable(note = TRUE)
```

<img src="man/figures/README-reliability-1.png" style="width:100.0%"
alt="A table of reliability coefficients for five personality scales." />

## Learn more

- [Getting started](https://wjschne.github.io/apa7/articles/apa7.html):
  table notes, defaults, table widths, and formatting functions.
- Articles on each kind of table:
  [linear regression](https://wjschne.github.io/apa7/articles/regression.html),
  [logistic, count, and survival
  regression](https://wjschne.github.io/apa7/articles/regression-outcomes.html),
  [robust, Bayesian, and other
  regression](https://wjschne.github.io/apa7/articles/regression-other.html),
  [multilevel
  models](https://wjschne.github.io/apa7/articles/multilevel.html),
  [ANOVA](https://wjschne.github.io/apa7/articles/anova.html), [marginal
  means](https://wjschne.github.io/apa7/articles/marginal-means.html),
  [marginaleffects
  output](https://wjschne.github.io/apa7/articles/marginaleffects.html),
  [hypothesis
  tests](https://wjschne.github.io/apa7/articles/htest.html),
  [descriptive
  statistics](https://wjschne.github.io/apa7/articles/descriptives.html),
  [correlations](https://wjschne.github.io/apa7/articles/correlations.html),
  [contingency
  tables](https://wjschne.github.io/apa7/articles/chisquare.html),
  [reliability](https://wjschne.github.io/apa7/articles/reliability.html),
  [factor
  analysis](https://wjschne.github.io/apa7/articles/factor-analysis.html),
  [structural equation
  models](https://wjschne.github.io/apa7/articles/lavaan.html),
  [mediation](https://wjschne.github.io/apa7/articles/mediation.html),
  [meta-analysis](https://wjschne.github.io/apa7/articles/meta-analysis.html),
  and [tables built by
  hand](https://wjschne.github.io/apa7/articles/summarize.html).
- [apaquarto](https://wjschne.github.io/apaquarto/): write a complete
  APA-style manuscript in Quarto, with apa7 tables.

## Reference

Garcia, D. M., Schmitt, M. T., Branscombe, N. R., & Ellemers, N. (2010).
Women’s reactions to ingroup members who protest discriminatory
treatment: The importance of beliefs about inequality and response
appropriateness. *European Journal of Social Psychology, 40*(5),
733–745. https://doi.org/10.1002/ejsp.644
