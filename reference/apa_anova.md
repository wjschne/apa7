# Format ANOVA tables in APA style

Makes an analysis of variance source table with sums of squares, degrees
of freedom, mean squares, *F* tests, *p*-values, and effect sizes.
Values come from
[`parameters::model_parameters()`](https://easystats.github.io/parameters/reference/model_parameters.html),
and effect sizes come from the `effectsize` package (e.g.,
[`effectsize::eta_squared()`](https://easystats.github.io/effectsize/reference/eta_squared.html)).

## Usage

``` r
apa_anova(
  fit,
  anova_parameters = c("Parameter", "Sum_Squares", "df", "Mean_Square", "F", "p",
    "Effect_Size"),
  effect_size = c("eta", "omega", "epsilon"),
  partial = TRUE,
  generalized = FALSE,
  type = NULL,
  ci = getOption("apa7.ci", 0.95),
  residual_label = "Error",
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  ...,
  labels = NULL
)

# S3 method for class 'lm'
apa_anova(
  fit,
  anova_parameters = c("Parameter", "Sum_Squares", "df", "Mean_Square", "F", "p",
    "Effect_Size"),
  effect_size = c("eta", "omega", "epsilon"),
  partial = TRUE,
  generalized = FALSE,
  type = NULL,
  ci = getOption("apa7.ci", 0.95),
  residual_label = "Error",
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  ...,
  labels = NULL
)

# S3 method for class 'aovlist'
apa_anova(
  fit,
  anova_parameters = c("Parameter", "Sum_Squares", "df", "Mean_Square", "F", "p",
    "Effect_Size"),
  effect_size = c("eta", "omega", "epsilon"),
  partial = TRUE,
  generalized = FALSE,
  type = NULL,
  ci = getOption("apa7.ci", 0.95),
  residual_label = "Error",
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  ...,
  labels = NULL
)

# S3 method for class 'anova'
apa_anova(
  fit,
  anova_parameters = c("Parameter", "Sum_Squares", "df", "Mean_Square", "F", "p",
    "Effect_Size"),
  effect_size = c("eta", "omega", "epsilon"),
  partial = TRUE,
  generalized = FALSE,
  type = NULL,
  ci = getOption("apa7.ci", 0.95),
  residual_label = "Error",
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  ...,
  labels = NULL
)

# S3 method for class 'afex_aov'
apa_anova(
  fit,
  anova_parameters = c("Parameter", "df", "df_error", "Mean_Square", "F", "p",
    "Effect_Size"),
  effect_size = c("eta", "omega", "epsilon"),
  partial = TRUE,
  generalized = TRUE,
  type = NULL,
  ci = getOption("apa7.ci", 0.95),
  residual_label = "Error",
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  ...,
  labels = NULL
)

# S3 method for class 'merMod'
apa_anova(
  fit,
  anova_parameters = mixed_anova_parameters,
  effect_size = NULL,
  partial = TRUE,
  generalized = FALSE,
  type = NULL,
  ci = getOption("apa7.ci", 0.95),
  residual_label = "Error",
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  ddf = c("Kenward-Roger", "Satterthwaite"),
  ...,
  labels = NULL
)

# S3 method for class 'mixed'
apa_anova(
  fit,
  anova_parameters = c("Parameter", "df", "df_error", "F", "Chi2", "p", "Effect_Size"),
  effect_size = NULL,
  partial = TRUE,
  generalized = FALSE,
  type = NULL,
  ci = getOption("apa7.ci", 0.95),
  residual_label = "Error",
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  ...,
  labels = NULL
)

# Default S3 method
apa_anova(fit, ...)

# S3 method for class 'mlm'
apa_anova(
  fit,
  anova_parameters = manova_anova_parameters,
  effect_size = c("eta", "omega", "epsilon"),
  partial = TRUE,
  generalized = FALSE,
  type = NULL,
  ci = getOption("apa7.ci", 0.95),
  residual_label = "Error",
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  test = c("Pillai", "Wilks", "Hotelling-Lawley", "Roy"),
  univariate = FALSE,
  ...,
  labels = NULL
)

# S3 method for class 'manova'
apa_anova(
  fit,
  anova_parameters = manova_anova_parameters,
  effect_size = c("eta", "omega", "epsilon"),
  partial = TRUE,
  generalized = FALSE,
  type = NULL,
  ci = getOption("apa7.ci", 0.95),
  residual_label = "Error",
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  test = c("Pillai", "Wilks", "Hotelling-Lawley", "Roy"),
  univariate = FALSE,
  ...,
  labels = NULL
)

# S3 method for class 'Anova.mlm'
apa_anova(
  fit,
  anova_parameters = manova_anova_parameters,
  effect_size = c("eta", "omega", "epsilon"),
  partial = TRUE,
  generalized = FALSE,
  type = NULL,
  ci = getOption("apa7.ci", 0.95),
  residual_label = "Error",
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  test = NULL,
  univariate = FALSE,
  ...,
  labels = NULL
)

# S3 method for class 'svyglm'
apa_anova(
  fit,
  anova_parameters = mixed_anova_parameters,
  effect_size = NULL,
  partial = TRUE,
  generalized = FALSE,
  type = NULL,
  ci = getOption("apa7.ci", 0.95),
  residual_label = "Error",
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  ...,
  labels = NULL
)

# S3 method for class 'svyolr'
apa_anova(
  fit,
  anova_parameters = mixed_anova_parameters,
  effect_size = NULL,
  partial = TRUE,
  generalized = FALSE,
  type = NULL,
  ci = getOption("apa7.ci", 0.95),
  residual_label = "Error",
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  ...,
  labels = NULL
)
```

## Arguments

- fit:

  an `aov` or `lm` model, a repeated-measures `aov` model with an
  `Error()` term (class `aovlist`), an `afex` model (class `afex_aov`,
  or `mixed` from
  [`afex::mixed()`](https://rdrr.io/pkg/afex/man/mixed.html)), a linear
  mixed model from
  [`lme4::lmer()`](https://rdrr.io/pkg/lme4/man/lmer.html) or
  [`lmerTest::lmer()`](https://rdrr.io/pkg/lmerTest/man/lmer.html), a
  multivariate model from
  [`stats::manova()`](https://rdrr.io/r/stats/manova.html) or from
  [`stats::lm()`](https://rdrr.io/r/stats/lm.html) with several outcomes
  (class `mlm`), a survey-weighted model from
  [`survey::svyglm()`](https://rdrr.io/pkg/survey/man/svyglm.html) or
  [`survey::svyolr()`](https://rdrr.io/pkg/survey/man/svyolr.html), or
  an ANOVA table from
  [`stats::anova()`](https://rdrr.io/r/stats/anova.html),
  [`car::Anova()`](https://rdrr.io/pkg/car/man/Anova.html), or
  lmerTest's [`anova()`](https://rdrr.io/r/stats/anova.html).

- anova_parameters:

  columns to display. `"Effect_Size"` stands for whichever effect size
  `effect_size`, `partial`, and `generalized` select, and `"CI"` adds
  its confidence interval as \[*LL*, *UL*\]. Columns not in the ANOVA
  table are silently dropped.

- effect_size:

  effect size to display: `"eta"` (\\\eta^2\\, default), `"omega"`
  (\\\omega^2\\), or `"epsilon"` (\\\epsilon^2\\). If `NULL`, no effect
  size is computed. For linear mixed models (from lme4, lmerTest, or
  [`afex::mixed()`](https://rdrr.io/pkg/afex/man/mixed.html)), the
  default is `NULL`, and partial effect sizes are computed from *F* and
  its degrees of freedom on request; survey-weighted models have none.

- partial:

  if `TRUE` (default), partial effect sizes (e.g., \\\eta^2_p\\) are
  displayed. For one-way designs, partial and non-partial effect sizes
  are the same.

- generalized:

  if `TRUE`, generalized \\\eta^2\\ (\\\eta^2_G\\) is displayed instead,
  which is comparable across between- and within-subjects designs. Only
  for `effect_size = "eta"`.

- type:

  type of sums of squares for `aov` and `lm` models: `1` (sequential,
  default, as in
  [`stats::anova()`](https://rdrr.io/r/stats/anova.html)), `2`, or `3`.
  Types 2 and 3 are computed with
  [`car::Anova()`](https://rdrr.io/pkg/car/man/Anova.html). Type 3 tests
  are interpretable only when factors have sum-to-zero contrasts (e.g.,
  `contr.sum`) and covariates are centered. For linear mixed models, the
  type of hypothesis tests: `3` (default, as in lmerTest), `2`, or `1`.
  For survey-weighted models, `2` (default) or `3`. Ignored for ANOVA
  tables and `afex` models, which already have a type.

- ci:

  confidence level for the effect size interval, shown if
  `anova_parameters` includes `"CI"`. Intervals are two-sided, so a 90%
  interval excludes 0 when the *F* test is significant at \\\alpha\\ =
  .05, and its lower bound is 0 otherwise. Intervals of \\\omega^2\\ and
  \\\epsilon^2\\ are computed from the observed *F* (Steiger, 2004).
  Intervals are not shown for generalized \\\eta^2\\, because those
  computed by `effectsize` can exclude the point estimate. Nor are they
  shown for non-partial effect sizes (`partial = FALSE`) in designs with
  more than one effect or with repeated measures, because `effectsize`
  counts the other effects (or the differences between subjects) as
  error, which makes the intervals too wide. Nor are they shown for
  \\\omega^2\\ in designs with repeated measures, because its
  denominator includes the differences between subjects, which *F* does
  not reflect.

- residual_label:

  label for residual (error) rows

- starred:

  columns to star with significant *p*-values (e.g., `"F"`)

- bolded:

  columns to bold, if significant

- column_formats:

  column_formats object to format columns. If NULL, the default
  column_formats is used.

- ...:

  further arguments passed to
  [`parameters::model_parameters()`](https://easystats.github.io/parameters/reference/model_parameters.html)

- labels:

  named character vector of variable labels, named by the variables
  (e.g., `c(ses = "Socioeconomic status")`). Each variable is named by
  its label, as written, in the sources (e.g., an interaction of `ses`
  with `grade` becomes "Socioeconomic status × Grade"), headings, and
  note. Factor levels are not labeled. They are added to the default
  labels set with
  [`apa7_defaults()`](https://wjschne.github.io/apa7/reference/apa7_defaults.md)
  (`labels`, or the `labels` of `column_formats`), and replace them for
  the variables they name.

- ddf:

  for linear mixed models, method of approximating the denominator
  degrees of freedom: `"Kenward-Roger"` (default) or `"Satterthwaite"`
  (default with more than 2,000 rows of data, for which Kenward-Roger is
  slow)

- test:

  for multivariate models, the multivariate test statistic: `"Pillai"`
  (default), `"Wilks"`, `"Hotelling-Lawley"`, or `"Roy"`. For
  [`car::Anova()`](https://rdrr.io/pkg/car/man/Anova.html) tables, the
  statistic of the table by default.

- univariate:

  for multivariate models, if `TRUE`, the univariate ANOVA of each
  outcome instead of the multivariate tests. The outcomes must be given
  with [`cbind()`](https://rdrr.io/r/base/cbind.html) in the model
  formula.

## Value

`apa7_tbl` (tibble)

## Details

For repeated-measures models fit with `aov(y ~ a * b + Error(id / b))`,
each error stratum is introduced by a heading row ("Between subjects" or
"Within subjects"), and each stratum's error term follows its effects.

The note gives the sample size (*N*). For repeated-measures and mixed
models, it gives the number of observations and of subjects or clusters
(e.g., "*N* = 48 observations (Id: 16 clusters)."; afex ANOVAs count
each subject's mean in each cell of the within-subjects design). ANOVA
tables passed directly (from
[`anova()`](https://rdrr.io/r/stats/anova.html) or
[`car::Anova()`](https://rdrr.io/pkg/car/man/Anova.html)) have no data,
so their notes give no *N*.

Model comparisons (e.g., `anova(m1, m2)`) are not ANOVA source tables.
Use
[`apa_performance_comparison()`](https://wjschne.github.io/apa7/reference/apa_performance_comparison.md)
for them.

For `afex` models
([`afex::aov_car()`](https://rdrr.io/pkg/afex/man/aov_car.html),
[`afex::aov_ez()`](https://rdrr.io/pkg/afex/man/aov_car.html),
[`afex::aov_4()`](https://rdrr.io/pkg/afex/man/aov_car.html)), each
effect has its own error term, so the table shows each effect's degrees
of freedom (*df*~effect~, *df*~error~), mean squared error (*MSE*), *F*,
*p*, and effect size, as in `afex`'s own `nice()` tables. Degrees of
freedom and *p*-values reflect the sphericity correction set in `afex`
(Greenhouse-Geisser by default), and generalized \\\eta^2\\ is the
default effect size, as in `afex`.

For linear mixed models fit with
[`lme4::lmer()`](https://rdrr.io/pkg/lme4/man/lmer.html) or
[`lmerTest::lmer()`](https://rdrr.io/pkg/lmerTest/man/lmer.html), *F*
tests of the fixed effects come from the lmerTest package, which
approximates the denominator degrees of freedom with Kenward-Roger's
method (default, as in
[`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md),
which requires the pbkrtest package) or Satterthwaite's method
(`ddf = "Satterthwaite"`). Tests are Type III by default, as in
lmerTest, whose Type III tests do not depend on how factors are coded.
The table shows each effect's degrees of freedom (*df*~effect~,
*df*~error~), *F*, and *p*. Sums of squares and effect sizes have no
agreed-upon definition in mixed models, so they are not shown by
default. With `effect_size = "eta"` (or `"omega"` or `"epsilon"`),
partial effect sizes are computed from *F* and its degrees of freedom
(e.g.,
[`effectsize::F_to_eta2()`](https://easystats.github.io/effectsize/reference/F_to_eta2.html)),
which only approximates them. ANOVA tables made by lmerTest's
[`anova()`](https://rdrr.io/r/stats/anova.html) are displayed the same
way. Generalized linear mixed models
([`lme4::glmer()`](https://rdrr.io/pkg/lme4/man/glmer.html)) have no *F*
tests; use
[`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md)
for them.

For mixed models fit with
[`afex::mixed()`](https://rdrr.io/pkg/afex/man/mixed.html), the table
shows afex's tests of the fixed effects, whose type and method are set
when fitting the model (`type` is ignored). With `method = "S"` (default
in afex), `"KR"`, or `"nested-KR"`, the table is the same as for
`lmerTest` models: *F* tests with Kenward-Roger or Satterthwaite
denominator degrees of freedom, and optional partial effect sizes
computed from *F*. With `method = "LRT"` or `"PB"` (the methods
available for generalized linear mixed models), the table shows each
likelihood ratio test's \\\chi^2\\, *df*, and *p*. With `"PB"`, *p*
comes from a parametric bootstrap, and the note gives the number of
bootstrap samples. Effect sizes are not available for these tests. The
default `anova_parameters` include `"F"` and `"Chi2"`, and the table
keeps those its tests have. In tables of likelihood ratio tests, `"F"`
stands for `"Chi2"`.

For multivariate analyses of variance, from
[`stats::manova()`](https://rdrr.io/r/stats/manova.html) or from
[`stats::lm()`](https://rdrr.io/r/stats/lm.html) with several outcomes
(`lm(cbind(y1, y2) ~ x)`), the table has a row for each effect with its
multivariate test statistic (Pillai's trace by default; `test` chooses
Wilks's lambda, the Hotelling–Lawley trace, or Roy's largest root), its
approximate *F* test (*df*~1~, *df*~2~, *p*), and partial \\\eta^2\\,
computed from the approximate *F* and its degrees of freedom (e.g.,
[`effectsize::F_to_eta2()`](https://easystats.github.io/effectsize/reference/F_to_eta2.html)).
Sums of squares are sequential (Type I) by default, as in
[`stats::summary.manova()`](https://rdrr.io/r/stats/summary.manova.html);
`type = 2` or `3` gives
[`car::Anova()`](https://rdrr.io/pkg/car/man/Anova.html) tests.
[`car::Anova()`](https://rdrr.io/pkg/car/man/Anova.html) tables of such
models (class `Anova.mlm`) are displayed the same way. The intercept is
not shown. With `univariate = TRUE`, the table instead shows the
univariate ANOVA of each outcome, under a heading row for each outcome,
as a follow-up to the multivariate tests.

For survey-weighted generalized linear models
([`survey::svyglm`](https://rdrr.io/pkg/survey/man/svyglm.html)), each
term is tested with a design-based Wald *F* test, from
[`car::Anova()`](https://rdrr.io/pkg/car/man/Anova.html) with
`test.statistic = "F"`, which uses the design-based covariance matrix of
the coefficients and the design's degrees of freedom (the same tests as
[`survey::regTermTest()`](https://rdrr.io/pkg/survey/man/regTermTest.html)).
Factors with several levels get one test. Tests are Type II by default
(each term adjusted for the terms that do not contain it), or Type III
with `type = 3`. The table shows each term's degrees of freedom
(*df*~effect~, *df*~error~), *F*, and *p*. Sums of squares and effect
sizes are not defined for weighted design-based tests, so they are not
shown. ANOVA tables from [`anova()`](https://rdrr.io/r/stats/anova.html)
or [`car::Anova()`](https://rdrr.io/pkg/car/man/Anova.html) of an `lm`
fit to the same data would ignore the design.

## References

Greenhouse, S. W., & Geisser, S. (1959). On methods in the analysis of
profile data. *Psychometrika, 24*(2), 95–112.
[doi:10.1007/BF02289823](https://doi.org/10.1007/BF02289823)

Halekoh, U., & Højsgaard, S. (2014). A Kenward-Roger approximation and
parametric bootstrap methods for tests in linear mixed models: The R
package pbkrtest. *Journal of Statistical Software, 59*(9), 1–32.
[doi:10.18637/jss.v059.i09](https://doi.org/10.18637/jss.v059.i09)

Huynh, H., & Feldt, L. S. (1976). Estimation of the Box correction for
degrees of freedom from sample data in randomized block and split-plot
designs. *Journal of Educational Statistics, 1*(1), 69–82.
[doi:10.3102/10769986001001069](https://doi.org/10.3102/10769986001001069)

Kenward, M. G., & Roger, J. H. (1997). Small sample inference for fixed
effects from restricted maximum likelihood. *Biometrics, 53*(3),
983–997. [doi:10.2307/2533558](https://doi.org/10.2307/2533558)

Olejnik, S., & Algina, J. (2003). Generalized eta and omega squared
statistics: Measures of effect size for some common research designs.
*Psychological Methods, 8*(4), 434–447.
[doi:10.1037/1082-989X.8.4.434](https://doi.org/10.1037/1082-989X.8.4.434)

Satterthwaite, F. E. (1946). An approximate distribution of estimates of
variance components. *Biometrics Bulletin, 2*(6), 110–114.
[doi:10.2307/3002019](https://doi.org/10.2307/3002019)

Steiger, J. H. (2004). Beyond the *F* test: Effect size confidence
intervals and tests of close fit in the analysis of variance and
contrast analysis. *Psychological Methods, 9*(2), 164–182.
[doi:10.1037/1082-989X.9.2.164](https://doi.org/10.1037/1082-989X.9.2.164)

Pillai, K. C. S. (1955). Some new test criteria in multivariate
analysis. *The Annals of Mathematical Statistics, 26*(1), 117–121.
[doi:10.1214/aoms/1177728599](https://doi.org/10.1214/aoms/1177728599)

Wilks, S. S. (1932). Certain generalizations in the analysis of
variance. *Biometrika, 24*(3/4), 471–494.
[doi:10.1093/biomet/24.3-4.471](https://doi.org/10.1093/biomet/24.3-4.471)

Lumley, T. (2004). Analysis of complex survey samples. *Journal of
Statistical Software, 9*(8), 1–19.
[doi:10.18637/jss.v009.i08](https://doi.org/10.18637/jss.v009.i08)

## Examples

``` r
d <- mtcars
d$cyl <- factor(d$cyl)
d$am <- factor(d$am)
fit <- aov(mpg ~ cyl * am, data = d)
apa_anova(fit)
#> # A tibble: 4 × 7
#>   Source   `*SS*` `*df*` `*MS*` `*F*`   `*p*`   `*&eta;*^2^~p~`
#>   <chr>    <chr>  <chr>  <chr>  <chr>   <chr>   <chr>          
#> 1 Cyl      824.78  2     412.39 "44.85" "<.001" ".78"          
#> 2 Am        36.77  1      36.77 " 4.00" " .06 " ".13"          
#> 3 Cyl × Am  25.44  2      12.72 " 1.38" " .27 " ".10"          
#> 4 Error    239.06 26       9.19 ""      ""      ""             

# Omega squared with a 90% confidence interval
apa_anova(
  fit,
  anova_parameters = c(
    "Parameter", "Sum_Squares", "df", "Mean_Square", "F", "p",
    "Effect_Size", "CI"
  ),
  effect_size = "omega",
  ci = .90
)
#> # A tibble: 4 × 8
#>   Source   `*SS*` `*df*` `*MS*` `*F*`   `*p*`   `*&omega;*^2^~p~` `90% CI`    
#>   <chr>    <chr>  <chr>  <chr>  <chr>   <chr>   <chr>             <chr>       
#> 1 Cyl      824.78  2     412.39 "44.85" "<.001" ".73"             "[.58, .82]"
#> 2 Am        36.77  1      36.77 " 4.00" " .06 " ".09"             "[.00, .30]"
#> 3 Cyl × Am  25.44  2      12.72 " 1.38" " .27 " ".02"             "[.00, .23]"
#> 4 Error    239.06 26       9.19 ""      ""      ""                ""          

# Type 2 sums of squares (requires the car package)
if (requireNamespace("car", quietly = TRUE)) {
  apa_anova(fit, type = 2)
}
#> # A tibble: 4 × 7
#>   Source   `*SS*` `*df*` `*MS*` `*F*`   `*p*`   `*&eta;*^2^~p~`
#>   <chr>    <chr>  <chr>  <chr>  <chr>   <chr>   <chr>          
#> 1 Cyl      456.40  2     228.20 "24.82" "<.001" ".66"          
#> 2 Am        36.77  1      36.77 " 4.00" " .06 " ".13"          
#> 3 Cyl × Am  25.44  2      12.72 " 1.38" " .27 " ".10"          
#> 4 Error    239.06 26       9.19 ""      ""      ""             
if (requireNamespace("afex", quietly = TRUE)) {
  data(obk.long, package = "afex")
  fit_afex <- afex::aov_ez(
    "id", "value", obk.long,
    between = "treatment", within = "phase", fun_aggregate = mean
  )
  apa_anova(fit_afex)
}
#> Registered S3 method overwritten by 'lme4':
#>   method           from
#>   na.action.merMod car 
#> Contrasts set to contr.sum for the following variables: treatment
#> # A tibble: 3 × 7
#>   Effect        `*df*~effect~` `*df*~error~` `*MSE*` `*F*` `*p*` `*&eta;*^2^~G~`
#>   <chr>         <chr>          <chr>         <chr>   <chr> <chr> <chr>          
#> 1 Treatment     2.00           13.00         6.41     2.91  .09  .27            
#> 2 Phase         1.74           22.64         0.81    19.29 <.001 .21            
#> 3 Treatment × … 3.48           22.64         0.81     5.43  .004 .13            
if (requireNamespace("lme4", quietly = TRUE) &&
  requireNamespace("lmerTest", quietly = TRUE) &&
  requireNamespace("pbkrtest", quietly = TRUE)) {
  fit_lmer <- lme4::lmer(
    Reaction ~ Days + (Days | Subject),
    data = lme4::sleepstudy
  )
  apa_anova(fit_lmer)
}
#> # A tibble: 1 × 5
#>   Effect `*df*~effect~` `*df*~error~` `*F*` `*p*`
#>   <chr>  <chr>          <chr>         <chr> <chr>
#> 1 Days   1              17.00         45.85 <.001
if (requireNamespace("afex", quietly = TRUE)) {
  fit_mixed <- afex::mixed(
    Reaction ~ Days + (Days | Subject),
    data = lme4::sleepstudy,
    progress = FALSE
  )
  apa_anova(fit_mixed)
}
#> Contrasts set to contr.sum for the following variables: Subject
#> Numerical variables NOT centered on 0: Days
#> If in interactions, interpretation of lower order (e.g., main) effects difficult.
#> # A tibble: 1 × 5
#>   Effect `*df*~effect~` `*df*~error~` `*F*` `*p*`
#>   <chr>  <chr>          <chr>         <chr> <chr>
#> 1 Days   1              17.00         45.85 <.001
# Multivariate analysis of variance
if (requireNamespace("carData", quietly = TRUE)) {
  fit_manova <- manova(
    cbind(post.test.1, post.test.2, post.test.3) ~ group,
    data = carData::Baumann
  )
  apa_anova(fit_manova)
  apa_anova(fit_manova, test = "Wilks")
  # Univariate follow-ups
  apa_anova(fit_manova, univariate = TRUE)
}
#> # A tibble: 9 × 7
#>   Source      `*SS*`     `*df*` `*MS*`   `*F*`  `*p*`   `*&eta;*^2^`
#>   <chr>       <chr>      <chr>  <chr>    <chr>  <chr>   <chr>       
#> 1 Post test 1 ""         ""     ""       ""     ""      ""          
#> 2  Group      "108.12"   " 2"   "54.06"  "5.32" ".007"  ".14"       
#> 3  Error      "640.50"   "63"   "10.17"  ""     ""      ""          
#> 4 Post test 2 ""         ""     ""       ""     ""      ""          
#> 5  Group      " 95.12"   " 2"   "47.56"  "8.41" "<.001" ".21"       
#> 6  Error      "356.41"   "63"   " 5.66"  ""     ""      ""          
#> 7 Post test 3 ""         ""     ""       ""     ""      ""          
#> 8  Group      "  357.30" " 2"   "178.65" "4.48" ".02"   ".12"       
#> 9  Error      "2,511.68" "63"   " 39.87" ""     ""      ""          
# Design-based tests of each term of a survey-weighted regression
if (requireNamespace("survey", quietly = TRUE) &&
  requireNamespace("car", quietly = TRUE)) {
  data(api, package = "survey")
  design <- survey::svydesign(
    id = ~1,
    strata = ~stype,
    weights = ~pw,
    fpc = ~fpc,
    data = apistrat
  )
  survey::svyglm(api00 ~ ell + meals + stype, design = design) |>
    apa_anova()
}
#> # A tibble: 3 × 5
#>   Effect `*df*~effect~` `*df*~error~` `*F*`  `*p*`
#>   <chr>  <chr>          <chr>         <chr>  <chr>
#> 1 Ell    1              193             2.66  .10 
#> 2 Meals  1              193           207.51 <.001
#> 3 Stype  2              193            79.99 <.001
```
