# Descriptive Statistics Tables

``` r

library(apa7)
library(flextable)
library(ftExtra)
library(dplyr)
library(tidyr)
library(forcats)
library(stringr)
apa7_defaults(font_family = "Open Sans", line_spacing = 1.5)
```

## Automatic Summaries with the `apa_descriptives` Function

The first table of most empirical papers describes the sample.
`apa_descriptives` makes this table: for each continuous variable, its
mean and standard deviation, *M* (*SD*), and for each categorical
variable, the number and percentage of respondents at each level, *n*
(%). Numeric variables are treated as continuous, and factors, character
vectors, and logical vectors as categorical. Each categorical variable
has a heading row, with its levels indented below it.

### Data Set Summaries

The `survey` data set in the MASS package ([Ripley & Venables,
2009](#ref-ripleyMASSSupportFunctions2009)) has the answers of 237
statistics students to a short questionnaire. Without groups, there is
one column for the whole sample:

``` r

d_survey <- MASS::survey |>
  mutate(
    Exer = fct_recode(
      Exer, 
      Frequently = "Freq") |> 
      fct_relevel("Frequently", after = Inf),
    Smoke = fct_recode(
      Smoke, 
      Occasionally = "Occas", 
      Regularly = "Regul") |> 
      fct_relevel("Heavy", after = Inf)
  ) |> 
  select(Age, 
         `Height (cm)` = Height, 
         `Pulse (beats per minute)` = Pulse, 
         Smoking = Smoke, 
         Exercise = Exer,
         Sex)


apa_descriptives(d_survey, format_variable_names = FALSE) |>
  apa_flextable(note = TRUE)
```

| Variable | Total (N = 237) |
|----|----|
| Age, M (SD) | 20.37 (6.47) |
| Height (cm), M (SD) | 172.38 (9.85) |
| Pulse (beats per minute), M (SD) | 74.15 (11.69) |
| Smoking, n (%) |  |
| Never | 189 (80.1) |
| Occasionally | 19 (8.1) |
| Regularly | 17 (7.2) |
| Heavy | 11 (4.7) |
| Exercise, n (%) |  |
| None | 24 (10.1) |
| Some | 98 (41.4) |
| Frequently | 115 (48.5) |
| Sex, n (%) |  |
| Female | 118 (50.0) |
| Male | 118 (50.0) |
| Note. Values are M (SD) for continuous variables and n (%) for categorical variables. Percentages are of nonmissing responses. Missing values: 28 for Height (cm), 45 for Pulse (beats per minute), 1 for Smoking, and 1 for Sex. |  |

Variables are named by their formatted names unless `labels` gives
better ones. Percentages are of the non-missing responses, and the note
lists the number of missing values of each variable that has any.

### Groups

With `by`, each group gets a column, with its size in the header,
followed by a column for the whole sample (`total = FALSE` leaves it
out). Rows whose group is missing are left out, and the note says how
many.

``` r

apa_descriptives(
  d_survey,
  format_variable_names = FALSE,
  by = Sex
) |>
  apa_flextable(note = TRUE)
```

| Variable | Female (n = 118) | Male (n = 118) | Total (N = 236) |
|----|----|----|----|
| Age, M (SD) | 20.41 (6.91) | 20.33 (6.07) | 20.37 (6.49) |
| Height (cm), M (SD) | 165.69 (6.15) | 178.83 (8.38) | 172.38 (9.87) |
| Pulse (beats per minute), M (SD) | 75.13 (11.41) | 73.20 (12.00) | 74.16 (11.72) |
| Smoking, n (%) |  |  |  |
| Never | 99 (83.9) | 89 (76.1) | 188 (80.0) |
| Occasionally | 9 (7.6) | 10 (8.5) | 19 (8.1) |
| Regularly | 5 (4.2) | 12 (10.3) | 17 (7.2) |
| Heavy | 5 (4.2) | 6 (5.1) | 11 (4.7) |
| Exercise, n (%) |  |  |  |
| None | 11 (9.3) | 13 (11.0) | 24 (10.2) |
| Some | 58 (49.2) | 40 (33.9) | 98 (41.5) |
| Frequently | 49 (41.5) | 65 (55.1) | 114 (48.3) |
| Note. Values are M (SD) for continuous variables and n (%) for categorical variables. Percentages are of nonmissing responses. Missing values: 28 for Height (cm), 45 for Pulse (beats per minute), and 1 for Smoking. Respondents with a missing value of Sex (n = 1) are not included. |  |  |  |

Table 1

Characteristics of Students by Sex

### Skewed Variables and Group Differences

Age is strongly skewed in this sample (most students are about 20, a few
much older), so its median and interquartile range, *Mdn* (*IQR*),
describe it better. `continuous` sets the description of particular
variables.

With `test = "auto"`, a *p* column tests the group differences: Welch’s
*t* test (two groups) or Welch’s one-way ANOVA (more groups) for
variables described by their mean, the Kruskal–Wallis test for variables
described by their median, and the chi-square test of independence for
categorical variables. When a categorical variable’s table has an
expected count below 5, where the chi-square approximation is poor,
Fisher’s exact test is used for that variable instead, and the note
names it (`test = "chisq"` or `test = "fisher"` uses one test for all
categorical variables). Tests are not shown by default, because many
journals discourage testing baseline differences in randomized trials,
where any difference is due to chance.

``` r

apa_descriptives(
  d_survey,
  by = Sex,
  continuous = c(Age = "median_iqr"),
  test = "auto",
  format_variable_names = FALSE
) |>
  apa_flextable(note = TRUE)
```

| Variable | Female (n = 118) | Male (n = 118) | Total (N = 236) | p |
|----|----|----|----|----|
| Age, Mdn (IQR) | 18.42 (2.48) | 18.87 (2.37) | 18.58 (2.52) |  .04  |
| Height (cm), M (SD) | 165.69 (6.15) | 178.83 (8.38) | 172.38 (9.87) | \<.001 |
| Pulse (beats per minute), M (SD) | 75.13 (11.41) | 73.20 (12.00) | 74.16 (11.72) |  .26  |
| Smoking, n (%) |  |  |  |  .31  |
| Never | 99 (83.9) | 89 (76.1) | 188 (80.0) |  |
| Occasionally | 9 (7.6) | 10 (8.5) | 19 (8.1) |  |
| Regularly | 5 (4.2) | 12 (10.3) | 17 (7.2) |  |
| Heavy | 5 (4.2) | 6 (5.1) | 11 (4.7) |  |
| Exercise, n (%) |  |  |  |  .06  |
| None | 11 (9.3) | 13 (11.0) | 24 (10.2) |  |
| Some | 58 (49.2) | 40 (33.9) | 98 (41.5) |  |
| Frequently | 49 (41.5) | 65 (55.1) | 114 (48.3) |  |
| Note. Values are M (SD) or Mdn (IQR) for continuous variables and n (%) for categorical variables. Percentages are of nonmissing responses. Missing values: 28 for Height (cm), 45 for Pulse (beats per minute), and 1 for Smoking. Respondents with a missing value of Sex (n = 1) are not included. p-values are from Welch’s t tests (variables described by M (SD)), Kruskal–Wallis tests (variables described by Mdn (IQR)), and chi-square tests of independence (categorical variables) comparing the groups of Sex. Mdn = median; IQR = interquartile range. |  |  |  |  |

Table 2

Characteristics of Students by Sex With Tests of Group Differences

### Two Grouping Variables

With two variables in `by`, as in a factorial design, there is a column
for each combination of their groups. The groups of the first variable
are headings that span the columns of the second:

``` r

apa_descriptives(
  d_survey,
  variables = c(Age, `Height (cm)`, `Pulse (beats per minute)`),
  by = c(Sex, Exercise),
  format_variable_names = FALSE
) |>
  apa_flextable(note = TRUE)
```

| Variable | Female |  |  |  | Male |  |  | Total (N = 236) |
|----|----|----|----|----|----|----|----|----|
|  | None (n = 11) | Some (n = 58) | Frequently (n = 49) |  | None (n = 13) | Some (n = 40) | Frequently (n = 65) |  |
| Age, M (SD) | 22.33 (7.35) | 20.29 (8.24) | 20.11 (4.83) |  | 20.76 (7.02) | 19.92 (3.52) | 20.50 (7.10) | 20.37 (6.49) |
| Height (cm), M (SD) | 163.00 (4.80) | 164.84 (5.89) | 167.13 (6.42) |  | 173.96 (9.62) | 177.81 (8.20) | 180.35 (7.94) | 172.38 (9.87) |
| Pulse (beats per minute), M (SD) | 71.43 (11.41) | 77.00 (10.27) | 73.61 (12.49) |  | 80.50 (15.20) | 75.03 (13.50) | 70.68 (9.59) | 74.16 (11.72) |
| Note. Values are M (SD) for continuous variables. Missing values: 28 for Height (cm) and 45 for Pulse (beats per minute). Respondents with a missing value of Sex or Exercise (n = 1) are not included. |  |  |  |  |  |  |  |  |

Table 3

Characteristics of Students by Sex and Exercise

By default, the only total is that of the whole sample. `total = "all"`
adds the totals of each group of both variables, and `total = FALSE`
leaves out all totals. Combinations without respondents are left out,
and the note names them. There are no tests with two grouping variables.
For main effects and the interaction, use
[`apa_anova`](https://wjschne.github.io/apa7/articles/anova.md).

### Missing Values and Ranges

By default, the note lists the missing values. With `missing = "row"`,
each variable with missing values gets a “Missing” row with the number
of missing values in each column instead. With `range = TRUE`, each
continuous variable gets a “Range” row with its minimum and maximum:

``` r

apa_descriptives(
  d_survey,
  by = Sex,
  missing = "row",
  format_variable_names = FALSE
) |>
  apa_flextable(note = TRUE)
```

| Variable | Female (n = 118) | Male (n = 118) | Total (N = 236) |
|----|----|----|----|
| Age, M (SD) | 20.41 (6.91) | 20.33 (6.07) | 20.37 (6.49) |
| Height (cm), M (SD) | 165.69 (6.15) | 178.83 (8.38) | 172.38 (9.87) |
| Missing | 16 | 12 | 28 |
| Pulse (beats per minute), M (SD) | 75.13 (11.41) | 73.20 (12.00) | 74.16 (11.72) |
| Missing | 23 | 22 | 45 |
| Smoking, n (%) |  |  |  |
| Never | 99 (83.9) | 89 (76.1) | 188 (80.0) |
| Occasionally | 9 (7.6) | 10 (8.5) | 19 (8.1) |
| Regularly | 5 (4.2) | 12 (10.3) | 17 (7.2) |
| Heavy | 5 (4.2) | 6 (5.1) | 11 (4.7) |
| Missing | 0 | 1 | 1 |
| Exercise, n (%) |  |  |  |
| None | 11 (9.3) | 13 (11.0) | 24 (10.2) |
| Some | 58 (49.2) | 40 (33.9) | 98 (41.5) |
| Frequently | 49 (41.5) | 65 (55.1) | 114 (48.3) |
| Note. Values are M (SD) for continuous variables and n (%) for categorical variables. Percentages are of nonmissing responses. Missing rows give the number of missing values. Respondents with a missing value of Sex (n = 1) are not included. |  |  |  |

Table 4

Characteristics of Students by Sex With Ranges and Missing Values

### One Column for Each Statistic

Tables of scale scores often have a column for each statistic. Name the
statistics in `summary_functions`, the same way as in `apa_cor` (e.g.,
`"n"`, `"M"`, `"SD"`, `"Median"`, `"IQR"`, `"Range"`, `"Skewness"`, and
`"Kurtosis"`), or give a named list of your own functions. Every
variable must be numeric.

The `epi.bfi` data set in the psychTools package has the Big Five scale
scores of 231 college students:

``` r

d_personality <- psychTools::epi.bfi |>
  select(
    Openness = bfopen,
    Conscientiousness = bfcon,
    Extraversion = bfext,
    Agreeableness = bfagree,
    Neuroticism = bfneur
  )

apa_descriptives(
  d_personality,
  summary_functions = c("M", "SD", "Range", "Skewness", "Kurtosis")
) |>
  apa_flextable(note = TRUE)
```

| Variable | M | SD | Range | Skewness | Kurtosis |
|----|----|----|----|----|----|
| Openness | 123.43 | 20.51 | 73.00–173.00 | −0.16 | −0.16 |
| Conscientiousness | 113.25 | 21.88 | 53.00–178.00 | −0.02 |  0.23 |
| Extraversion | 102.18 | 26.45 | 8.00–168.00 | −0.41 |  0.51 |
| Agreeableness | 125.00 | 18.14 | 74.00–167.00 | −0.21 | −0.27 |
| Neuroticism |  87.97 | 23.34 | 34.00–152.00 |  0.07 | −0.55 |
| Note. N = 231. Ranges are the minimum and maximum. |  |  |  |  |  |

Table 5

Descriptive Statistics of the Big Five Scales

With `by`, each group’s statistics go under a heading. `reliability`
adds a column of reliabilities, from a vector named by the variables or
from a table made by `apa_reliability` whose scales have the names of
the variables. These scores of the `bfi` data set in the psych package
have three items each:

``` r

bfi_scales <- list(
  Agreeableness = c("A2", "A3", "A5"),
  Conscientiousness = c("C1", "C2", "C3"),
  Neuroticism = c("N1", "N2", "N3")
)

lapply(bfi_scales, \(items) rowMeans(psych::bfi[items])) |>
  as.data.frame() |>
  mutate(Gender = factor(psych::bfi$gender, labels = c("Male", "Female"))) |>
  apa_descriptives(
    by = Gender,
    total = FALSE,
    summary_functions = c("n", "M", "SD"),
    reliability = apa_reliability(psych::bfi, scales = bfi_scales)
  ) |>
  apa_flextable(note = TRUE)
```

| Variable | Male (n = 919) |  |  |  | Female (n = 1,881) |  |  | α |
|----|----|----|----|----|----|----|----|----|
|  | n | M | SD |  | n | M | SD |  |
| Agreeableness | 899 | 4.40 | 1.06 |  | 1,836 | 4.77 | 0.94 | .72 |
| Conscientiousness | 900 | 4.31 | 1.00 |  | 1,842 | 4.43 | 0.96 | .63 |
| Neuroticism | 905 | 3.02 | 1.29 |  | 1,843 | 3.31 | 1.36 | .82 |
| Note. α = Cronbach’s α. |  |  |  |  |  |  |  |  |

Table 6

Descriptive Statistics of Three Scales by Gender

### Options

- `categorical` treats numeric codes (e.g., 1 = yes, 0 = no) as
  categories.
- `digits` and `percent_digits` set the decimal places of the statistics
  and the percentages.
- `format_variable_names = FALSE` keeps unlabeled variable names exactly
  as they are.

For tables with other layouts, see [Building tables by
hand](https://wjschne.github.io/apa7/articles/summarize.md), which shows
how to make any data frame into an APA-style table.

## References

Ripley, B., & Venables, B. (2009). *MASS: Support functions and datasets
for Venables and Ripley’s MASS* (pp. 7.3–66). Comprehensive R Archive
Network. <https://doi.org/10.32614/CRAN.package.MASS>
