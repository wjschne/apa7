# Correlations

``` r

library(apa7)
library(dplyr)
library(flextable)
library(ftExtra)
library(tidyr)
library(stringr)
library(correlation)
apa7_defaults(font_family = "Open Sans", line_spacing = 1.5)
```

Correlation matrices look simple enough…until you try to make one by
hand in MS Word. The `apa_cor` function can remove most of the tedium by
formatting most of what can automated, and any finishing touches can be
added with a styling function.

The examples use the `epi.bfi` data set from the psychTools package
([Revelle, 2019](#ref-revellePsychToolsToolsAccompany2019)), which has
personality, depression, and anxiety scores for 231 participants in
studies at Northwestern University’s Personality, Motivation, and
Cognition Laboratory. Openness, conscientiousness, extraversion,
agreeableness, and neuroticism are Big Five scale scores, and depression
is the Beck Depression Inventory score.

``` r

d_personality <- psychTools::epi.bfi |>
  select(
    Openness = bfopen,
    Conscientiousness = bfcon,
    Extraversion = bfext,
    Agreeableness = bfagree,
    Neuroticism = bfneur,
    Depression = bdi
  )
```

`apa_cor` returns a table that is displayed in APA style in documents,
with significant correlations starred. In the console, it is an ordinary
tibble.

``` r

tbl_cor <- apa_cor(d_personality)
tbl_cor
```

| Variable |  | M | SD | 1 |  | 2 |  | 3 |  | 4 |  | 5 |  | 6 |  |
|----|----|----|----|----|----|----|----|----|----|----|----|----|----|----|----|
| 1.  | Openness | 123.43 | 20.51 | — |  |  |  |  |  |  |  |  |  |  |  |
| 2.  | Conscientiousness | 113.25 | 21.88 | .31 | \*\*\* | — |  |  |  |  |  |  |  |  |  |
| 3.  | Extraversion | 102.18 | 26.45 | .46 | \*\*\* | .27 | \*\*\* | — |  |  |  |  |  |  |  |
| 4.  | Agreeableness | 125.00 | 18.14 | .39 | \*\*\* | .45 | \*\*\* | .48 | \*\*\* | — |  |  |  |  |  |
| 5.  | Neuroticism |  87.97 | 23.34 | .29 | \*\*\* | .04 |  | .04 |  | −.04 |  | — |  |  |  |
| 6.  | Depression |   6.78 |  5.78 | −.08 |  | −.18 | \*\* | −.14 | \* | −.14 | \* | .47 | \*\*\* | — |  |

Table 1

Correlations Among Personality and Depression

`apa_note` writes the table’s note. The text is in markdown, and it does
not start with “*Note*.” because apaquarto adds that:

``` r

apa_note(tbl_cor)
```

    [1] "*N* = 231. ^\\* ^*p*&nbsp;≤&nbsp;.05. ^\\*\\* ^*p*&nbsp;≤&nbsp;.01. ^\\*\\*\\* ^*p*&nbsp;≤&nbsp;.001."

With [apaquarto](https://wjschne.github.io/apaquarto/), use `apa_note`
in the `apa-note` chunk option (e.g.,
`#| apa-note: !expr apa7::apa_note(tbl_cor)`), with the table made in an
earlier chunk. Without apaquarto, `apa_flextable(note = TRUE)` puts the
note below the table, as in the rest of this article:

``` r

apa_flextable(tbl_cor, note = TRUE)
```

| Variable |  | M | SD | 1 |  | 2 |  | 3 |  | 4 |  | 5 |  | 6 |  |
|----|----|----|----|----|----|----|----|----|----|----|----|----|----|----|----|
| 1.  | Openness | 123.43 | 20.51 | — |  |  |  |  |  |  |  |  |  |  |  |
| 2.  | Conscientiousness | 113.25 | 21.88 | .31 | \*\*\* | — |  |  |  |  |  |  |  |  |  |
| 3.  | Extraversion | 102.18 | 26.45 | .46 | \*\*\* | .27 | \*\*\* | — |  |  |  |  |  |  |  |
| 4.  | Agreeableness | 125.00 | 18.14 | .39 | \*\*\* | .45 | \*\*\* | .48 | \*\*\* | — |  |  |  |  |  |
| 5.  | Neuroticism |  87.97 | 23.34 | .29 | \*\*\* | .04 |  | .04 |  | −.04 |  | — |  |  |  |
| 6.  | Depression |   6.78 |  5.78 | −.08 |  | −.18 | \*\* | −.14 | \* | −.14 | \* | .47 | \*\*\* | — |  |
| Note. N = 231. \* p ≤ .05. \*\* p ≤ .01. \*\*\* p ≤ .001. |  |  |  |  |  |  |  |  |  |  |  |  |  |  |  |

Table 2

Correlations Among Personality and Depression With a Note

Significant correlations can be bolded instead.

``` r

d_personality |>
  apa_cor(bold_significant = TRUE) |>
  apa_flextable(note = TRUE)
```

| Variable |  | M | SD | 1 | 2 | 3 | 4 | 5 | 6 |
|----|----|----|----|----|----|----|----|----|----|
| 1.  | Openness | 123.43 | 20.51 |  —     |  |  |  |  |  |
| 2.  | Conscientiousness | 113.25 | 21.88 |  .31 |  —     |  |  |  |  |
| 3.  | Extraversion | 102.18 | 26.45 |  .46 |  .27 |  —     |  |  |  |
| 4.  | Agreeableness | 125.00 | 18.14 |  .39 |  .45 |  .48 |  —     |  |  |
| 5.  | Neuroticism |  87.97 | 23.34 |  .29 |  .04 |  .04 | −.04 | —     |  |
| 6.  | Depression |   6.78 |  5.78 | −.08 | −.18 | −.14 | −.14 | .47 | — |
| Note. N = 231. Correlations significant at p ≤ .05 are bolded. |  |  |  |  |  |  |  |  |  |

Table 3

Correlations With Significant Correlations in Bold

## Summary functions

You can include any named list of summary functions:

``` r

# Named list of descriptive functions
my_summaries <- list(Mdn = median, "*IQR*" = IQR)

apa_cor(d_personality,
        summary_functions = my_summaries,
        star_significant = FALSE) |>
  apa_flextable(note = TRUE)
```

| Variable       |                   | Mdn | IQR   | 1      | 2      | 3      | 4      | 5     | 6   |
|----------------|-------------------|-----|-------|--------|--------|--------|--------|-------|-----|
| 1.             | Openness          | 125 | 26.50 |  —     |        |        |        |       |     |
| 2.             | Conscientiousness | 114 | 29.50 |  .31   |  —     |        |        |       |     |
| 3.             | Extraversion      | 104 | 30.50 |  .46   |  .27   |  —     |        |       |     |
| 4.             | Agreeableness     | 126 | 24.50 |  .39   |  .45   |  .48   |  —     |       |     |
| 5.             | Neuroticism       |  90 | 34.00 |  .29   |  .04   |  .04   | −.04   | —     |     |
| 6.             | Depression        |   6 |  6.00 | −.08   | −.18   | −.14   | −.14   | .47   | —   |
| Note. N = 231. |                   |     |       |        |        |        |        |       |     |

Table 4

Correlations Among Personality and Depression With Medians and
Interquartile Ranges

You can also use a plain vector of descriptive functions from these
options:
`"IQR", "Interquartile Range", "Kurtosis", "MAD", "Median Absolute Deviation", "M", "Mean", "Med", "Median", "n", "N", "Quantile", "Range", "SD", "Skewness", "Var", "Variance"`

``` r

my_summaries <- c("n", "M", "SD", "Skewness", "Kurtosis")

apa_cor(d_personality, summary_functions = my_summaries) |>
  apa_flextable(note = TRUE)
```

| Variable |  | n | M | SD | Skewness | Kurtosis | 1 |  | 2 |  | 3 |  | 4 |  | 5 |  | 6 |  |
|----|----|----|----|----|----|----|----|----|----|----|----|----|----|----|----|----|----|----|
| 1.  | Openness | 231 | 123.43 | 20.51 | −0.16 | −0.16 | — |  |  |  |  |  |  |  |  |  |  |  |
| 2.  | Conscientiousness | 231 | 113.25 | 21.88 | −0.02 |  0.23 | .31 | \*\*\* | — |  |  |  |  |  |  |  |  |  |
| 3.  | Extraversion | 231 | 102.18 | 26.45 | −0.41 |  0.51 | .46 | \*\*\* | .27 | \*\*\* | — |  |  |  |  |  |  |  |
| 4.  | Agreeableness | 231 | 125.00 | 18.14 | −0.21 | −0.27 | .39 | \*\*\* | .45 | \*\*\* | .48 | \*\*\* | — |  |  |  |  |  |
| 5.  | Neuroticism | 231 |  87.97 | 23.34 |  0.07 | −0.55 | .29 | \*\*\* | .04 |  | .04 |  | −.04 |  | — |  |  |  |
| 6.  | Depression | 231 |   6.78 |  5.78 |  1.29 |  1.50 | −.08 |  | −.18 | \*\* | −.14 | \* | −.14 | \* | .47 | \*\*\* | — |  |
| Note. N = 231. \* p ≤ .05. \*\* p ≤ .01. \*\*\* p ≤ .001. |  |  |  |  |  |  |  |  |  |  |  |  |  |  |  |  |  |  |

Table 5

Correlations Among Personality and Depression With Additional Summary
Statistics

## Reliabilities on the Diagonal

In some fields, it is customary to put the reliability of each scale in
parentheses on the diagonal. Give `reliability` a vector named by the
variables, and say what the values are with `reliability_coefficient`.
Variables without a reliability keep the dash. These scale scores of the
`bfi` data set from the psych package have three items each:

``` r

bfi_scales <- list(
  Agreeableness = c("A2", "A3", "A5"),
  Conscientiousness = c("C1", "C2", "C3"),
  Neuroticism = c("N1", "N2", "N3")
)

d_bfi <- lapply(bfi_scales, \(items) rowMeans(psych::bfi[items])) |>
  as.data.frame() |>
  mutate(Age = psych::bfi$age)

apa_cor(
  d_bfi,
  reliability = c(Agreeableness = .72, Conscientiousness = .63, Neuroticism = .82),
  reliability_coefficient = "alpha"
) |>
  apa_flextable(note = TRUE)
```

| Variable |  | M | SD | 1 |  | 2 |  | 3 |  | 4 |  |
|----|----|----|----|----|----|----|----|----|----|----|----|
| 1.  | Agreeableness |  4.65 |  1.00 | (.72 | ) |  |  |  |  |  |  |
| 2.  | Conscientiousness |  4.39 |  0.97 | .21 | \*\*\* | (.63 | ) |  |  |  |  |
| 3.  | Neuroticism |  3.21 |  1.34 | −.15 | \*\*\* | −.06 | \*\*\* | (.82 | ) |  |  |
| 4.  | Age | 28.78 | 11.13 | .13 | \*\*\* | .07 | \*\*\* | −.11 | \*\*\* | — |  |
| Note. n = 2,684–2,748 for each correlation. Values in parentheses on the diagonal are Cronbach’s α. \*\*\* p ≤ .001. |  |  |  |  |  |  |  |  |  |  |  |

Table 6

Correlations With Reliabilities on the Diagonal

A table made by `apa_reliability` whose scales have the names of the
variables works too, so that there are no numbers to copy. With
`reliability_coefficient = "omega"`, the diagonal has McDonald’s
ω_(total) instead of Cronbach’s α:

``` r

apa_cor(
  d_bfi,
  reliability = apa_reliability(psych::bfi, scales = bfi_scales),
  reliability_coefficient = "omega"
) |>
  apa_flextable(note = TRUE)
```

| Variable |  | M | SD | 1 |  | 2 |  | 3 |  | 4 |  |
|----|----|----|----|----|----|----|----|----|----|----|----|
| 1.  | Agreeableness |  4.65 |  1.00 | (.72 | ) |  |  |  |  |  |  |
| 2.  | Conscientiousness |  4.39 |  0.97 | .21 | \*\*\* | (.64 | ) |  |  |  |  |
| 3.  | Neuroticism |  3.21 |  1.34 | −.15 | \*\*\* | −.06 | \*\*\* | (.83 | ) |  |  |
| 4.  | Age | 28.78 | 11.13 | .13 | \*\*\* | .07 | \*\*\* | −.11 | \*\*\* | — |  |
| Note. n = 2,684–2,748 for each correlation. Values in parentheses on the diagonal are McDonald’s ωtotal ([McDonald,](#ref-mcdonaldTestTheoryUnified1999)[ ](#ref-mcdonaldTestTheoryUnified1999)[1999](#ref-mcdonaldTestTheoryUnified1999)) from a one-factor model. \*\*\* p ≤ .001. |  |  |  |  |  |  |  |  |  |  |  |

Table 7

Correlations With Reliabilities From apa_reliability

## Options

`apa_cor` decides what the table shows:

- `alpha` *p*-value thresholds for one, two, and three stars (with
  `bold_significant = TRUE`, only the first is used). Default:
  `c(.05, .01, .001)`
- `digits` Number of decimal places. Default: `2`
- `bold_significant` Whether to bold significant correlations instead of
  starring them. Default: `FALSE`
- `star_significant` Whether to star significant correlations. Default:
  `TRUE`
- `significance_note` Whether the note explains the stars (or bolding).
  The note does not explain them if no correlations are significant.
  Default: `TRUE`
- `keep_empty_star_columns` Whether correlation columns without
  significant correlations keep their star columns, so that all
  correlation columns have the same width. Default: `TRUE`
- `reliability` and `reliability_coefficient` Reliabilities to show on
  the diagonal, and what they are. Default: `NULL` (dashes)

`apa_flextable` decides how it looks:

- `note` `TRUE` for the note from `apa_note`, or a markdown-formatted
  note of your own. Default: `NULL` (no note)
- `font_family` Font family (typeface). Default: `Times New Roman`
- `font_size` Font size (in points). Default: `12`
- `text_color` Text color. Default: `black`
- `border_color` Table border color. Default: `black`
- `border_width` Table border width (in points). Default: `0.5`
- `line_spacing` Text line spacing. Default: `2`
- `table_width` Width of the table (e.g., `.5` for half the page width).
  Default: the full width of the page

The defaults of the styling options can be set for all tables with
`apa7_defaults`. For example,

``` r

d_personality |>
  apa_cor(
    alpha = 0.001,
    digits = 2,
    bold_significant = TRUE,
    significance_note = TRUE,
    summary_functions = my_summaries
  ) |>
  apa_flextable(
    note = TRUE,
    font_family = "Arial",
    font_size = 10,
    text_color = "darkred",
    border_color = "royalblue4",
    border_width = 1,
    line_spacing = 2
  )
```

| Variable |  | n | M | SD | Skewness | Kurtosis | 1 | 2 | 3 | 4 | 5 | 6 |
|----|----|----|----|----|----|----|----|----|----|----|----|----|
| 1.  | Openness | 231 | 123.43 | 20.51 | −0.16 | −0.16 |  —     |  |  |  |  |  |
| 2.  | Conscientiousness | 231 | 113.25 | 21.88 | −0.02 |  0.23 |  .31 |  —     |  |  |  |  |
| 3.  | Extraversion | 231 | 102.18 | 26.45 | −0.41 |  0.51 |  .46 |  .27 |  —     |  |  |  |
| 4.  | Agreeableness | 231 | 125.00 | 18.14 | −0.21 | −0.27 |  .39 |  .45 |  .48 |  —     |  |  |
| 5.  | Neuroticism | 231 |  87.97 | 23.34 |  0.07 | −0.55 |  .29 |  .04 |  .04 | −.04 | —     |  |
| 6.  | Depression | 231 |   6.78 |  5.78 |  1.29 |  1.50 | −.08 | −.18 | −.14 | −.14 | .47 | — |
| Note. N = 231. Correlations significant at p ≤ .001 are bolded. |  |  |  |  |  |  |  |  |  |  |  |  |

Table 8

Correlations With Alternative Styling

To remove summary statistics entirely, set `summary_functions` to `NA`
or `NULL`.

``` r

apa_cor(d_personality, summary_functions = NA) |>
  apa_flextable(note = TRUE)
```

| Variable |  | 1 |  | 2 |  | 3 |  | 4 |  | 5 |  | 6 |  |
|----|----|----|----|----|----|----|----|----|----|----|----|----|----|
| 1.  | Openness | — |  |  |  |  |  |  |  |  |  |  |  |
| 2.  | Conscientiousness | .31 | \*\*\* | — |  |  |  |  |  |  |  |  |  |
| 3.  | Extraversion | .46 | \*\*\* | .27 | \*\*\* | — |  |  |  |  |  |  |  |
| 4.  | Agreeableness | .39 | \*\*\* | .45 | \*\*\* | .48 | \*\*\* | — |  |  |  |  |  |
| 5.  | Neuroticism | .29 | \*\*\* | .04 |  | .04 |  | −.04 |  | — |  |  |  |
| 6.  | Depression | −.08 |  | −.18 | \*\* | −.14 | \* | −.14 | \* | .47 | \*\*\* | — |  |
| Note. N = 231. \* p ≤ .05. \*\* p ≤ .01. \*\*\* p ≤ .001. |  |  |  |  |  |  |  |  |  |  |  |  |  |

Table 9

Correlations Without Summary Statistics

## Two Samples in One Table

A table can show two samples at once, with one below the diagonal and
the other above it. Give `apa_cor` a named list of two data frames that
have the same variables. Here are the ages and test scores of the men
and women in the `sat.act` data from the psych package:

``` r

d_scores <- psych::sat.act |>
  rename(Age = age, `SAT verbal` = SATV, `SAT quantitative` = SATQ)
score_names <- c("Age", "ACT", "SAT verbal", "SAT quantitative")

apa_cor(list(
  Men = d_scores[d_scores$gender == 1, score_names],
  Women = d_scores[d_scores$gender == 2, score_names]
)) |>
  apa_flextable(note = TRUE)
```

| Variable |  | Men |  |  | Women |  | 1 |  | 2 |  | 3 |  | 4 |  |
|----|----|----|----|----|----|----|----|----|----|----|----|----|----|----|
|  |  | M | SD |  | M | SD |  |  |  |  |  |  |  |  |
| 1.  | Age |  25.86 |   9.74 |  |  25.45 |   9.37 | — |  | .08 |  | −.03 |  | −.09 |  |
| 2.  | ACT |  28.79 |   5.06 |  |  28.42 |   4.69 | .15 | \* | — |  | .53 | \*\*\* | .58 | \*\*\* |
| 3.  | SAT verbal | 615.11 | 114.16 |  | 610.66 | 112.31 | −.06 |  | .61 | \*\*\* | — |  | .63 | \*\*\* |
| 4.  | SAT quantitative | 635.87 | 116.02 |  | 596.00 | 113.07 | .04 |  | .60 | \*\*\* | .68 | \*\*\* | — |  |
| Note. Correlations for Men (n = 245–247) are below the diagonal, and correlations for Women (n = 442–453) are above it. \* p ≤ .05. \*\*\* p ≤ .001. |  |  |  |  |  |  |  |  |  |  |  |  |  |  |

Table 10

Correlations of Age and Test Scores for Men and Women

The note says which triangle is which, and gives the sample size of
each. Sizes have a range when some pairs of variables have missing
values. The two can also be different kinds of correlations of the same
variables, such as ordinary correlations below the diagonal and partial
correlations (from
[`correlation::correlation`](https://easystats.github.io/correlation/reference/correlation.html))
above it.

## Three or More Samples

With three or more samples, such as the studies of an article, each has
a matrix of its own under a heading with its name and sample size.
Again, give `apa_cor` a named list of data frames with the same
variables. `split` makes the list from one data frame with a grouping
variable. Here are the measurements of three species of iris:

``` r

split(iris[1:4], iris$Species) |>
  apa_cor() |>
  apa_flextable(note = TRUE)
```

| Variable |  | M | SD | 1 |  | 2 |  | 3 |  | 4 |  |
|----|----|----|----|----|----|----|----|----|----|----|----|
| setosa (n = 50) |  |  |  |  |  |  |  |  |  |  |  |
| 1.  | Sepal length | 5.01 | 0.35 | — |  |  |  |  |  |  |  |
| 2.  | Sepal width | 3.43 | 0.38 | .74 | \*\*\* | — |  |  |  |  |  |
| 3.  | Petal length | 1.46 | 0.17 | .27 |  | .18 |  | — |  |  |  |
| 4.  | Petal width | 0.25 | 0.11 | .28 |  | .23 |  | .33 | \* | — |  |
| versicolor (n = 50) |  |  |  |  |  |  |  |  |  |  |  |
| 1.  | Sepal length | 5.94 | 0.52 | — |  |  |  |  |  |  |  |
| 2.  | Sepal width | 2.77 | 0.31 | .53 | \*\*\* | — |  |  |  |  |  |
| 3.  | Petal length | 4.26 | 0.47 | .75 | \*\*\* | .56 | \*\*\* | — |  |  |  |
| 4.  | Petal width | 1.33 | 0.20 | .55 | \*\*\* | .66 | \*\*\* | .79 | \*\*\* | — |  |
| virginica (n = 50) |  |  |  |  |  |  |  |  |  |  |  |
| 1.  | Sepal length | 6.59 | 0.64 | — |  |  |  |  |  |  |  |
| 2.  | Sepal width | 2.97 | 0.32 | .46 | \*\*\* | — |  |  |  |  |  |
| 3.  | Petal length | 5.55 | 0.55 | .86 | \*\*\* | .40 | \*\* | — |  |  |  |
| 4.  | Petal width | 2.03 | 0.27 | .28 | \* | .54 | \*\*\* | .32 | \* | — |  |
| Note. \* p ≤ .05. \*\* p ≤ .01. \*\*\* p ≤ .001. |  |  |  |  |  |  |  |  |  |  |  |

Table 11

Correlations of Flower Measurements in Three Species of Iris

Stars and `p_adjust` apply to each sample separately. In `apa_text`,
name the sample first (e.g.,
`c("setosa", "Sepal.Length", "Sepal.Width")`).

## Correlations Within and Between Groups

When cases are in groups, such as pupils in schools or daily reports of
the same people, two variables can be related differently within groups
than between them. Name the grouping variable with `by`, and the table
shows correlations within groups below the diagonal and between groups
above it. Here are the verbal IQ, socioeconomic status, and test scores
of pupils in 131 Dutch schools:

``` r

apa_cor(
  nlme::bdf[c("schoolNR", "IQ.verb", "ses", "langPOST", "aritPOST")],
  by = "schoolNR",
  labels = c(
    schoolNR = "school",
    IQ.verb = "Verbal IQ",
    ses = "SES",
    langPOST = "Language",
    aritPOST = "Arithmetic"
  )
) |>
  apa_flextable(note = TRUE)
```

| Variable |  | M | SDwithin | SDbetween | ICC | 1 |  | 2 |  | 3 |  | 4 |  |
|----|----|----|----|----|----|----|----|----|----|----|----|----|----|
| 1.  | Verbal IQ | 11.83 | 1.95 | 1.01 | .12 | — |  | .53 | \*\*\* | .77 | \*\*\* | .71 | \*\*\* |
| 2.  | SES | 27.81 | 9.19 | 6.47 | .29 | .28 | \*\*\* | — |  | .48 | \*\*\* | .47 | \*\*\* |
| 3.  | Language | 40.93 | 8.02 | 5.26 | .23 | .59 | \*\*\* | .34 | \*\*\* | — |  | .89 | \*\*\* |
| 4.  | Arithmetic | 19.44 | 5.68 | 3.97 | .28 | .50 | \*\*\* | .31 | \*\*\* | .63 | \*\*\* | — |  |
| Note. Correlations within groups (n = 2,287) are below the diagonal, and correlations between groups (of the group means, n = 131 groups) are above it. Groups are defined by school. ICC = intraclass correlation. \*\*\* p ≤ .001. |  |  |  |  |  |  |  |  |  |  |  |  |  |

Table 12

Correlations of Pupil Characteristics Within and Between Schools

The correlations within schools are of pupils’ deviations from their
school’s mean. Those between schools are of the school means. The two
standard deviations are those within schools and of the school means,
and the ICC is the proportion of variance between schools.

Means of small groups have considerable sampling error, which biases the
correlations between groups. With only a few cases in each group and low
ICCs, a multilevel model that separates the two levels is a better
choice.

## Correlations Between Two Sets of Variables

Sometimes only the correlations between two sets of variables matter,
such as those of personality traits with several outcomes. Name the
variables that go in the columns, and the others go in the rows. The
means and standard deviations of the variables in the columns are at the
bottom:

``` r

d_outcomes <- psychTools::epi.bfi |>
  select(
    Openness = bfopen,
    Conscientiousness = bfcon,
    Extraversion = bfext,
    Agreeableness = bfagree,
    Neuroticism = bfneur,
    Depression = bdi,
    `Trait anxiety` = traitanx,
    `State anxiety` = stateanx
  )

apa_cor(
  d_outcomes,
  columns = c("Depression", "Trait anxiety", "State anxiety")
) |>
  apa_flextable(note = TRUE)
```

| Variable | M | SD | Depression | Trait anxiety | State anxiety |
|----|----|----|----|----|----|
| Openness | 123.43 | 20.51 | −.08     |  −.11     |  −.04     |
| Conscientiousness | 113.25 | 21.88 | −.18\*\*    |  −.29\*\*\* |  −.14\*   |
| Extraversion | 102.18 | 26.45 | −.14\*   |  −.39\*\*\* |  −.15\*   |
| Agreeableness | 125.00 | 18.14 | −.14\*   |  −.31\*\*\* |  −.19\*\*    |
| Neuroticism |  87.97 | 23.34 |  .47\*\*\* |   .59\*\*\* |   .49\*\*\* |
| M |  |  | 6.78     | 39.01     | 39.85     |
| SD |  |  | 5.78     |  9.52     | 11.48     |
| Note. N = 231. \* p ≤ .05. \*\* p ≤ .01. \*\*\* p ≤ .001. |  |  |  |  |  |

Table 13

Correlations of Personality With Depression and Anxiety

With `show_ci = TRUE`, each correlation has its confidence interval
beside it. Intervals take a lot of room, so this table leaves out the
means and standard deviations:

``` r

d_outcomes |>
  select(-`State anxiety`) |>
  apa_cor(
    columns = c("Depression", "Trait anxiety"),
    show_ci = TRUE,
    summary_functions = NULL
  ) |>
  apa_flextable(note = TRUE)
```

| Variable | Depression |  |  | Trait anxiety |  |
|----|----|----|----|----|----|
|  | r | 95% CI |  | r | 95% CI |
| Openness | −.08     | \[−.20,  .05\] |  | −.11     | \[−.23,  .02\] |
| Conscientiousness | −.18\*\*    | \[−.30, −.05\] |  | −.29\*\*\* | \[−.41, −.17\] |
| Extraversion | −.14\*   | \[−.26, −.01\] |  | −.39\*\*\* | \[−.50, −.28\] |
| Agreeableness | −.14\*   | \[−.27, −.01\] |  | −.31\*\*\* | \[−.42, −.18\] |
| Neuroticism |  .47\*\*\* | \[ .36,  .56\] |  |  .59\*\*\* | \[ .50,  .67\] |
| Note. N = 231. CI = confidence interval. \* p ≤ .05. \*\* p ≤ .01. \*\*\* p ≤ .001. |  |  |  |  |  |

Table 14

Correlations of Personality With Depression and Trait Anxiety, With
Confidence Intervals

The output of `correlation::correlation(x, y)`, where `x` and `y` are
data frames with the two sets of variables, makes the same kind of
table.

## Customization

The styling options of `apa_flextable` are minimal, but flextable allows
for all kinds of customization. Just place whatever code from flextable
you want after `apa_flextable`. Here I set the width to 50%, and I place
a footnote in a specific cell in the table body.

``` r

apa_cor(d_personality) |>
  apa_flextable(table_width = .5) |>
  flextable::footnote(
    i = 2,
    j = "Variable",
    value = flextable::as_paragraph("This is a footnote."),
    part = "body"
  )
```

    Warning in apa_flextable(apa_cor(d_personality), table_width = 0.5): The table is too wide: its longest words and numbers need 5.2 inches, and its
    width is 3.2 inches.
    ℹ They will be split or overlap. Make the table wider (e.g., `table_width =
      "page"` or "landscape", or `#| apa-twocolumn: true` in a two-column
      document), its `font_size` smaller, or show fewer columns.

| Variable |  | M | SD | 1 |  | 2 |  | 3 |  | 4 |  | 5 |  | 6 |  |
|----|----|----|----|----|----|----|----|----|----|----|----|----|----|----|----|
| 1.  | Openness | 123.43 | 20.51 | — |  |  |  |  |  |  |  |  |  |  |  |
| 2.  | Conscientiousness1 | 113.25 | 21.88 | .31 | \*\*\* | — |  |  |  |  |  |  |  |  |  |
| 3.  | Extraversion | 102.18 | 26.45 | .46 | \*\*\* | .27 | \*\*\* | — |  |  |  |  |  |  |  |
| 4.  | Agreeableness | 125.00 | 18.14 | .39 | \*\*\* | .45 | \*\*\* | .48 | \*\*\* | — |  |  |  |  |  |
| 5.  | Neuroticism |  87.97 | 23.34 | .29 | \*\*\* | .04 |  | .04 |  | −.04 |  | — |  |  |  |
| 6.  | Depression |   6.78 |  5.78 | −.08 |  | −.18 | \*\* | −.14 | \* | −.14 | \* | .47 | \*\*\* | — |  |
| 1This is a footnote. |  |  |  |  |  |  |  |  |  |  |  |  |  |  |  |

Table 15

Correlations Styled With flextable Functions

## Changing the tibble

Because `apa_cor` returns a tibble, you can change it with dplyr and
tidyr functions before passing it to `apa_flextable` (or to a table
function from another package). Here we add a row title.

``` r

apa_cor(d_personality) |>
  mutate(apa7listcolumn = str_trim(apa7listcolumn)) |>
  unite(col = Variable, 
        apa7listcolumn, 
        Variable, 
        sep = "&thinsp;") |>
  add_row(Variable = "Row title", .before = 1) |>
  apa_flextable(no_format_columns = "Variable") |>
  padding(i = 2:7,
          j = 1,
          padding.left = 15)
```

| Variable | M | SD | 1 |  | 2 |  | 3 |  | 4 |  | 5 |  | 6 |  |
|----|----|----|----|----|----|----|----|----|----|----|----|----|----|----|
| Row title |  |  |  |  |  |  |  |  |  |  |  |  |  |  |
| 1. Openness | 123.43 | 20.51 | — |  |  |  |  |  |  |  |  |  |  |  |
| 2. Conscientiousness | 113.25 | 21.88 | .31 | \*\*\* | — |  |  |  |  |  |  |  |  |  |
| 3. Extraversion | 102.18 | 26.45 | .46 | \*\*\* | .27 | \*\*\* | — |  |  |  |  |  |  |  |
| 4. Agreeableness | 125.00 | 18.14 | .39 | \*\*\* | .45 | \*\*\* | .48 | \*\*\* | — |  |  |  |  |  |
| 5. Neuroticism |  87.97 | 23.34 | .29 | \*\*\* | .04 |  | .04 |  | −.04 |  | — |  |  |  |
| 6. Depression |   6.78 |  5.78 | −.08 |  | −.18 | \*\* | −.14 | \* | −.14 | \* | .47 | \*\*\* | — |  |

Table 16

Correlations With a Row Title

## Other Kinds of Correlations

`apa_cor` computes the correlations with
[`correlation::correlation`](https://easystats.github.io/correlation/reference/correlation.html)
from the [correlation](https://easystats.github.io/correlation/)
package: by default, Pearson correlations with unadjusted *p*-values.
Depression scores are skewed, as the skewness in the summary statistics
above shows, so rank correlations are a reasonable alternative. The
`method` argument chooses the kind of correlation. For example, Spearman
rank correlations:

``` r

apa_cor(d_personality, method = "spearman") |>
  apa_flextable(note = TRUE)
```

| Variable |  | M | SD | 1 |  | 2 |  | 3 |  | 4 |  | 5 |  | 6 |  |
|----|----|----|----|----|----|----|----|----|----|----|----|----|----|----|----|
| 1.  | Openness | 123.43 | 20.51 | — |  |  |  |  |  |  |  |  |  |  |  |
| 2.  | Conscientiousness | 113.25 | 21.88 | .32 | \*\*\* | — |  |  |  |  |  |  |  |  |  |
| 3.  | Extraversion | 102.18 | 26.45 | .43 | \*\*\* | .25 | \*\*\* | — |  |  |  |  |  |  |  |
| 4.  | Agreeableness | 125.00 | 18.14 | .39 | \*\*\* | .43 | \*\*\* | .50 | \*\*\* | — |  |  |  |  |  |
| 5.  | Neuroticism |  87.97 | 23.34 | .28 | \*\*\* | .04 |  | .05 |  | −.04 |  | — |  |  |  |
| 6.  | Depression |   6.78 |  5.78 | −.10 |  | −.16 | \* | −.13 | \* | −.11 |  | .47 | \*\*\* | — |  |
| Note. Values are Spearman correlations. N = 231. \* p ≤ .05. \*\*\* p ≤ .001. |  |  |  |  |  |  |  |  |  |  |  |  |  |  |  |

Table 17

Spearman Rank Correlations Among Personality and Depression

The note says what kind of correlations are shown. Other options for
`method` include:

| Option        | Correlation                     |
|:--------------|:--------------------------------|
| `pearson`     | Pearson’s Correlation (default) |
| `spearman`    | Spearman’s Rank Correlation     |
| `kendall`     | Kendall’s Rank Correlation      |
| `biserial`    | Biserial Correlation            |
| `polychoric`  | Polychoric Correlation          |
| `tetrachoric` | Tetrachoric Correlation         |
| `biweight`    | Biweight midcorrelation         |
| `distance`    | Distance Correlation            |
| `percentage`  | Percentage Bend Correlation     |
| `blomqvist`   | Blomqvist’s coefficient         |
| `hoeffding`   | Hoeffding’s D                   |
| `gamma`       | Gamma Correlation               |
| `gaussian`    | for Gaussian Rank correlation   |
| `shepherd`    | for Shepherd’s Pi correlation   |

To adjust the *p*-values (and so the stars) for multiple comparisons,
use `p_adjust` (e.g., `p_adjust = "holm"`), and the note says how they
were adjusted. Partial correlations, each controlling for the other
variables in the table, need only `partial = TRUE`:

``` r

apa_cor(d_personality, partial = TRUE) |>
  apa_flextable(note = TRUE)
```

| Variable |  | M | SD | 1 |  | 2 |  | 3 |  | 4 |  | 5 |  | 6 |  |
|----|----|----|----|----|----|----|----|----|----|----|----|----|----|----|----|
| 1.  | Openness | 123.43 | 20.51 | — |  |  |  |  |  |  |  |  |  |  |  |
| 2.  | Conscientiousness | 113.25 | 21.88 | .10 |  | — |  |  |  |  |  |  |  |  |  |
| 3.  | Extraversion | 102.18 | 26.45 | .31 | \*\*\* | .01 |  | — |  |  |  |  |  |  |  |
| 4.  | Agreeableness | 125.00 | 18.14 | .20 | \*\* | .35 | \*\*\* | .33 | \*\*\* | — |  |  |  |  |  |
| 5.  | Neuroticism |  87.97 | 23.34 | .37 | \*\*\* | .10 |  | −.02 |  | −.15 | \* | — |  |  |  |
| 6.  | Depression |   6.78 |  5.78 | −.17 | \* | −.16 | \* | −.06 |  | .05 |  | .51 | \*\*\* | — |  |
| Note. Values are partial Pearson correlations, each controlling for all other variables in the table. N = 231. \* p ≤ .05. \*\* p ≤ .01. \*\*\* p ≤ .001. |  |  |  |  |  |  |  |  |  |  |  |  |  |  |  |

Table 18

Partial Correlations Among Personality and Depression

Partial correlations can differ considerably from ordinary correlations.
With zero-order correlations, openness and extraversion correlate at
.27, but once other personality variables are held constant, the partial
correlation between them is close to zero.

Other arguments of
[`correlation::correlation`](https://easystats.github.io/correlation/reference/correlation.html)
(e.g., `robust = TRUE`, `winsorize = .2`, or `multilevel = TRUE`) can be
given to `apa_cor` as well. Variable names with spaces work for every
kind of correlation, because `apa_cor` gives the variables internal
names while it computes the correlations. (Called directly,
[`correlation::correlation`](https://easystats.github.io/correlation/reference/correlation.html)
does not accept such names for partial or multilevel correlations.)

The output of
[`correlation::correlation`](https://easystats.github.io/correlation/reference/correlation.html)
can also be given to `apa_cor`:

``` r

correlation(d_personality, method = "spearman") |>
  apa_cor() |>
  apa_flextable(note = TRUE)
```

| Variable |  | M | SD | 1 |  | 2 |  | 3 |  | 4 |  | 5 |  | 6 |  |
|----|----|----|----|----|----|----|----|----|----|----|----|----|----|----|----|
| 1.  | Openness | 123.43 | 20.51 | — |  |  |  |  |  |  |  |  |  |  |  |
| 2.  | Conscientiousness | 113.25 | 21.88 | .32 | \*\*\* | — |  |  |  |  |  |  |  |  |  |
| 3.  | Extraversion | 102.18 | 26.45 | .43 | \*\*\* | .25 | \*\*\* | — |  |  |  |  |  |  |  |
| 4.  | Agreeableness | 125.00 | 18.14 | .39 | \*\*\* | .43 | \*\*\* | .50 | \*\*\* | — |  |  |  |  |  |
| 5.  | Neuroticism |  87.97 | 23.34 | .28 | \*\*\* | .04 |  | .05 |  | −.04 |  | — |  |  |  |
| 6.  | Depression |   6.78 |  5.78 | −.10 |  | −.16 |  | −.13 |  | −.11 |  | .47 | \*\*\* | — |  |
| Note. Values are Spearman correlations. p-values are adjusted for multiple comparisons with Holm’s method ([Holm,](#ref-holmSimpleSequentiallyRejective1979)[ ](#ref-holmSimpleSequentiallyRejective1979)[1979](#ref-holmSimpleSequentiallyRejective1979)). N = 231. \*\*\* p ≤ .001. |  |  |  |  |  |  |  |  |  |  |  |  |  |  |  |

Table 19

Spearman Rank Correlations Computed by the correlation Package

Here,
[`correlation::correlation`](https://easystats.github.io/correlation/reference/correlation.html)
adjusted the *p*-values with Holm’s method, its default, so the stars
are for the adjusted *p*-values, and the note says so. The means and
standard deviations come from the data that
[`correlation::correlation`](https://easystats.github.io/correlation/reference/correlation.html)
keeps with its results. Its output for grouped data and Bayesian
correlations are not yet supported.

## References

Holm, S. (1979). A simple sequentially rejective multiple test
procedure. *Scandinavian Journal of Statistics*, *6*(2), 65–70.
<https://www.jstor.org/stable/4615733>

McDonald, R. P. (1999). *Test theory: A unified treatment*. Lawrence
Erlbaum. <https://doi.org/10.4324/9781410601087>

Revelle, W. (2019). *psychTools: Tools to accompany the psych package
for psychological research* (Version 2.6.4) \[Computer software\].
Comprehensive R Archive Network.
<https://doi.org/10.32614/CRAN.package.psychTools>
