# Statistics for running text

Writes one result of an apa7 table as APA-style text (e.g., "*t*(26) =
-4.15, *p* \< .001"), to use in a sentence of a Quarto or R Markdown
document. The numbers are those of the table, with the same rounding, so
the text and the table agree.

## Usage

``` r
apa_text(x, row = NULL, statistics = NULL)
```

## Arguments

- x:

  a table made by
  [`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md),
  [`apa_performance()`](https://wjschne.github.io/apa7/reference/apa_performance.md),
  or
  [`apa_performance_comparison()`](https://wjschne.github.io/apa7/reference/apa_performance_comparison.md)
  from linear, generalized linear, mixed, and other regression models
  and meta-analyses (see Details for the functions), by
  [`apa_performance()`](https://wjschne.github.io/apa7/reference/apa_performance.md)
  from `lavaan` models, or by
  [`apa_anova()`](https://wjschne.github.io/apa7/reference/apa_anova.md),
  [`apa_htest()`](https://wjschne.github.io/apa7/reference/apa_htest.md),
  [`apa_means()`](https://wjschne.github.io/apa7/reference/apa_means.md),
  [`apa_contrasts()`](https://wjschne.github.io/apa7/reference/apa_means.md),
  [`apa_slopes()`](https://wjschne.github.io/apa7/reference/apa_means.md),
  [`apa_pairwise()`](https://wjschne.github.io/apa7/reference/apa_pairwise.md),
  [`apa_agreement()`](https://wjschne.github.io/apa7/reference/apa_agreement.md),
  [`apa_chisq()`](https://wjschne.github.io/apa7/reference/apa_chisq.md),
  [`apa_cor()`](https://wjschne.github.io/apa7/reference/apa_cor.md),
  [`apa_reliability()`](https://wjschne.github.io/apa7/reference/apa_reliability.md),
  or
  [`apa_loadings()`](https://wjschne.github.io/apa7/reference/apa_loadings.md)

- row:

  the result to report: the name of a variable, model term, or
  comparison, either as in the model (e.g., `"wt"`, `"cyl6"`, or
  `"wt:cyl6"`) or as shown in the table (e.g., `"Weight"` or `"4 - 6"`).
  Not needed when the table has only one result. When the same label
  appears under several headings, give the heading first (e.g.,
  `c("mpg", "4 - 6")`). For
  [`apa_performance_comparison()`](https://wjschne.github.io/apa7/reference/apa_performance_comparison.md),
  the name of a model, which is tested against the one before it (e.g.,
  `"Model 2"`). For
  [`apa_cor()`](https://wjschne.github.io/apa7/reference/apa_cor.md),
  the names of two variables (e.g., `c("mpg", "wt")`), in either order.
  For tables of several models or several kinds of tests, see Details.

- statistics:

  names of the statistics to include, in order (e.g., `c("t", "p")`). If
  `NULL` (default), the usual ones for the kind of table (see Details).

## Value

a character string of markdown. In PDF documents, Greek letters are
written as math symbols, because the default font of LaTeX lacks them.

## Details

The default statistics are:

|  |  |
|----|----|
| Table | Statistics |
| [`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md) | `"Coefficient"`, `"CI"`, `"t"` or `"z"` (or `"Chi2"`), `"p"` |
| [`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md) with ratios (e.g., odds ratios) | `"Exp_Coefficient"`, `"Exp_CI"`, `"z"`, `"p"` (`"Coefficient"` and `"CI"` for the constant) |
| [`apa_performance()`](https://wjschne.github.io/apa7/reference/apa_performance.md) | `"R2"` (or its counterpart, e.g., `"R1"` or `"R2_adjusted"`), `"F"` or `"Chi2"`, `"p"` |
| [`apa_performance_comparison()`](https://wjschne.github.io/apa7/reference/apa_performance_comparison.md) | `"deltaR2"`, `"F"` or `"Chi2"`, `"p"` (`"R2"` for the first model) |
| Bayesian models | `"Median"`, `"CI"`, `"pd"` (coefficients); `"R2"` (fit); `"ELPD_diff"`, `"ELPD_diff_SE"` (comparisons) |
| [`apa_cor()`](https://wjschne.github.io/apa7/reference/apa_cor.md) | the correlation (`"r"`, `"rho"`, or `"tau"`), `"p"`, `"CI"` |
| [`apa_anova()`](https://wjschne.github.io/apa7/reference/apa_anova.md) | `"F"` (or `"Chi2"`), `"p"`, `"Effect_Size"`, `"CI"` |
| [`apa_htest()`](https://wjschne.github.io/apa7/reference/apa_htest.md) | the test statistic (e.g., `"t"`, `"Chi2"`, `"W"`), `"p"`, `"Effect_Size"`, `"CI"` |
| [`apa_chisq()`](https://wjschne.github.io/apa7/reference/apa_chisq.md) | `"Chi2"`, `"p"`, `"Effect_Size"` |
| `apa_htest(test = "cor")` | the correlation (e.g., `"r"`), `"p"`, `"CI"` |
| [`apa_means()`](https://wjschne.github.io/apa7/reference/apa_means.md) | `"Estimate"`, `"CI"` |
| [`apa_performance()`](https://wjschne.github.io/apa7/reference/apa_performance.md) of `lavaan` models | the statistics in the table (e.g., `"Chi2"`, `"p_Chi2"`, `"CFI"`) |
| [`apa_reliability()`](https://wjschne.github.io/apa7/reference/apa_reliability.md) | `"alpha"`, `"CI"` |
| [`apa_loadings()`](https://wjschne.github.io/apa7/reference/apa_loadings.md) | `"Std_Loading"` |
| [`apa_contrasts()`](https://wjschne.github.io/apa7/reference/apa_means.md), [`apa_slopes()`](https://wjschne.github.io/apa7/reference/apa_means.md), [`apa_pairwise()`](https://wjschne.github.io/apa7/reference/apa_pairwise.md) | `"Estimate"`, `"CI"`, `"t"` or `"z"` (or `"W"` or `"V"`), `"p"`, `"Effect_Size"`, `"Effect_Size_CI"` |

Statistics that the table's results do not have are left out. Others can
be requested by the names used in
[`column_formats()`](https://wjschne.github.io/apa7/reference/column_formats.md)
(e.g., `"SE"`, `"Std_Coefficient"`, or `"Exp_Coefficient"` for odds
ratios), even when the table does not show them. An error lists the
statistics available. Standardized coefficients (and
`"Std_Coefficient_CI"`), exponentiated coefficients, and the intervals
of ANOVA effect sizes are available only when the table was made with
them. Intervals of exponentiated coefficients (`"Exp_CI"`) are available
whenever the table shows the coefficients.

An interval that does not follow its own estimate says what it is for.
For example, `"CI"` after `"Std_Coefficient"` is "95% CI for *B*",
because the interval is that of the unstandardized coefficient.

Degrees of freedom are part of the test statistic (e.g., *F*(2, 26)),
and the statistic of a chi-squared test of a contingency table includes
the sample size (e.g., \\\chi^2\\(2, *N* = 32)).

Regression models are supported if they are fit with
[`lm()`](https://rdrr.io/r/stats/lm.html),
[`glm()`](https://rdrr.io/r/stats/glm.html), or
[`MASS::glm.nb()`](https://rdrr.io/pkg/MASS/man/glm.nb.html);
[`lme4::lmer()`](https://rdrr.io/pkg/lme4/man/lmer.html),
[`lme4::glmer()`](https://rdrr.io/pkg/lme4/man/glmer.html),
[`glmmTMB::glmmTMB()`](https://rdrr.io/pkg/glmmTMB/man/glmmTMB.html), or
[`nlme::lme()`](https://rdrr.io/pkg/nlme/man/lme.html);
[`MASS::polr()`](https://rdrr.io/pkg/MASS/man/polr.html) or
[`ordinal::clm()`](https://rdrr.io/pkg/ordinal/man/clm.html);
[`nnet::multinom()`](https://rdrr.io/pkg/nnet/man/multinom.html);
[`survival::coxph()`](https://rdrr.io/pkg/survival/man/coxph.html),
[`survival::clogit()`](https://rdrr.io/pkg/survival/man/clogit.html), or
[`survival::survreg()`](https://rdrr.io/pkg/survival/man/survreg.html);
[`MASS::rlm()`](https://rdrr.io/pkg/MASS/man/rlm.html),
[`robustbase::lmrob()`](https://rdrr.io/pkg/robustbase/man/lmrob.html),
[`robustbase::glmrob()`](https://rdrr.io/pkg/robustbase/man/glmrob.html),
or
[`estimatr::lm_robust()`](https://declaredesign.org/r/estimatr/reference/lm_robust.html);
[`survey::svyglm()`](https://rdrr.io/pkg/survey/man/svyglm.html),
[`survey::svyolr()`](https://rdrr.io/pkg/survey/man/svyolr.html), or
[`survey::svycoxph()`](https://rdrr.io/pkg/survey/man/svycoxph.html);
[`geepack::geeglm()`](https://rdrr.io/pkg/geepack/man/geeglm.html) or
[`gee::gee()`](https://rdrr.io/pkg/gee/man/gee.html);
[`plm::plm()`](https://rdrr.io/pkg/plm/man/plm.html), fixest (e.g.,
[`fixest::feols()`](https://lrberge.github.io/fixest/reference/feols.html)),
or
[`ivreg::ivreg()`](https://zeileis.github.io/ivreg/reference/ivreg.html);
[`pscl::zeroinfl()`](https://rdrr.io/pkg/pscl/man/zeroinfl.html) or
[`pscl::hurdle()`](https://rdrr.io/pkg/pscl/man/hurdle.html);
[`logistf::logistf()`](https://rdrr.io/pkg/logistf/man/logistf.html);
[`robustlmm::rlmer()`](https://rdrr.io/pkg/robustlmm/man/rlmer.html);
WeightIt (e.g.,
[`WeightIt::glm_weightit()`](https://ngreifer.github.io/WeightIt/reference/glm_weightit.html));
mice (with [`lm()`](https://rdrr.io/r/stats/lm.html),
[`glm()`](https://rdrr.io/r/stats/glm.html),
[`lme4::lmer()`](https://rdrr.io/pkg/lme4/man/lmer.html), or
[`lme4::glmer()`](https://rdrr.io/pkg/lme4/man/glmer.html) analyses);
[`mgcv::gam()`](https://rdrr.io/pkg/mgcv/man/gam.html) or
[`mgcv::bam()`](https://rdrr.io/pkg/mgcv/man/bam.html);
[`quantreg::rq()`](https://rdrr.io/pkg/quantreg/man/rq.html);
[`betareg::betareg()`](https://rdrr.io/pkg/betareg/man/betareg.html);
[`nlme::gls()`](https://rdrr.io/pkg/nlme/man/gls.html);
[`ordinal::clmm()`](https://rdrr.io/pkg/ordinal/man/clmm.html) or
[`coxme::coxme()`](https://rdrr.io/pkg/coxme/man/coxme.html);
[`AER::tobit()`](https://rdrr.io/pkg/AER/man/tobit.html),
[`censReg::censReg()`](https://rdrr.io/pkg/censReg/man/censReg.html), or
[`VGAM::vglm()`](https://rdrr.io/pkg/VGAM/man/vglm.html) with the
[`VGAM::tobit()`](https://rdrr.io/pkg/VGAM/man/tobit.html) family;
[`lm()`](https://rdrr.io/r/stats/lm.html) with several outcomes;
[`metafor::rma()`](https://wviechtb.github.io/metafor/reference/rma.uni.html)
or
[`metafor::rma.mv()`](https://wviechtb.github.io/metafor/reference/rma.mv.html);
rstanarm or brms; or the rms package.

With
[`apa_performance()`](https://wjschne.github.io/apa7/reference/apa_performance.md)
of models without random effects, the test is that of the whole model
against a model with only a constant: the overall *F* test of linear
models (and of GLMs with an estimated dispersion), or the likelihood
ratio \\\chi^2\\ test of GLMs with a fixed dispersion (e.g., logistic
regression) and of ordinal, multinomial, survival, zero-inflated,
hurdle, beta, and Tobit models, and of `gls()` models (refit by maximum
likelihood). Pooled models after multiple imputation and quantile
regressions have a Wald *F* test, and additive models have no test.
[`robustbase::lmrob()`](https://rdrr.io/pkg/robustbase/man/lmrob.html)
and
[`estimatr::lm_robust()`](https://declaredesign.org/r/estimatr/reference/lm_robust.html)
models have a robust Wald test, survey-weighted models a design-based
Wald test, and generalized estimating equations a Wald test. Panel and
fixed-effects models have a Wald test against a model with only the
fixed effects, if there are any, and the within *R*^2^ after *R*^2^.
These tests use the model's own standard errors, but in lists of models
given `vcov`, they use those of `vcov`.
[`MASS::rlm()`](https://rdrr.io/pkg/MASS/man/rlm.html) models have
neither a test nor *R*^2^, so their text is the robust residual standard
deviation (`"Sigma_robust"`). The table does not show the test.

The
[`apa_performance()`](https://wjschne.github.io/apa7/reference/apa_performance.md)
table of an instrumental-variable model tests its instruments, so its
text does, too. Tests are named `"Weak_instruments"`, `"Wu_Hausman"`,
and `"Sargan"`, or as in the table. With several instrumented
predictors, add the predictor (e.g., `c("Weak_instruments", "educ")`).
In lists of these models, the name of a model gives its Wald test,
without *R*^2^, which is not valid for them.

A coefficient of a zero-inflated or hurdle model is named by its part
and its variable, with the part as in pscl or in the table (e.g.,
`c("zero", "ment")` or `c("Zero-inflation model", "Ment")`). The working
correlation of generalized estimating equations is not available,
because it is not a coefficient.

The smooth terms of additive models are named as in mgcv or in the table
(e.g., `"s(wt)"`), and their text has the effective degrees of freedom
(`"edf"`), *F* or \\\chi^2\\, and *p*. The *F* has no degrees of freedom
in parentheses, because the reference degrees of freedom that mgcv uses
are not in the table.

A coefficient of a model with several quantiles, several outcomes, or a
precision part, or of a first-stage table, is named by that part and its
variable (e.g., `c(".25", "wt")`, `c("mpg", "wt")`, or
`c("precision", "wt")`). So is a row of the
[`apa_performance()`](https://wjschne.github.io/apa7/reference/apa_performance.md)
table of the first two (e.g., `".25"` or `"mpg"`).

In tables of meta-analyses, `"Pooled estimate"` is the pooled effect,
and a study is named by its label.
[`apa_performance()`](https://wjschne.github.io/apa7/reference/apa_performance.md)
gives the omnibus test of the moderators and *R*^2^ (`"QM"`, or `"F"`
with Knapp-Hartung tests, and `"R2"`), or, without moderators, the test
of heterogeneity and \\I^2\\ (`"QE"` and `"I2"`).

A coefficient of a multinomial model is named by its outcome category
and its variable, with the category alone or as in the table (e.g.,
`c("4", "wt")` or `c("4 vs. 3", "wt")`). In a list of models, the model
comes first (e.g., `c("Model 2", "4", "wt")`). Odds, hazard, and time
ratios are `"Exp_Coefficient"`. The thresholds of ordinal models have no
tests.

In an
[`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md)
table of a list of models, a coefficient is named by its model and its
variable (e.g., `c("Model 2", "wt")`), or by its variable alone if only
one model has it. The name of a model alone (e.g., `"Model 2"`) gives
its fit, with the statistics of
[`apa_performance_comparison()`](https://wjschne.github.io/apa7/reference/apa_performance_comparison.md):
the change from the model before it, or, for the first model, *R*^2^ and
the test against a model with only a constant. A name that is both a
model's and a variable's is taken as the model's. In an
[`apa_performance()`](https://wjschne.github.io/apa7/reference/apa_performance.md)
table of a list of models, the name of a model gives the test of that
whole model, not its change. The fit of models of different kinds in one
list (e.g., a Cox model and a parametric survival model) is not
available.

Bayesian models (`rstanarm` and `brms`) have no tests or *p*-values, so
the text of a coefficient is its posterior median, its credible
interval, and its probability of direction. The random effects have
credible intervals too. In
[`apa_performance_comparison()`](https://wjschne.github.io/apa7/reference/apa_performance_comparison.md)
tables, the text of a model is its difference in ELPD from the best
model, with the standard error of the difference. In lists of models,
the name of a model gives its Bayesian *R*^2^, unless
`performance_parameters` include `"ELPD_diff"`.

For mixed models (and `gls()` models), the results are the fixed
effects, with the degrees of freedom of the table (e.g., Kenward-Roger).
When a `glmmTMB` model has several parts, a variable in more than one is
named after its part, as in the table or in glmmTMB (e.g.,
`c("Zero-inflation model", "mined")` or
`c("zero_inflated", "minedno")`), and in a list of models, after the
model and the part. The fit of a mixed model is its marginal and
conditional *R*^2^ (`"R2_marginal"` and `"R2_conditional"`), without a
test. In lists of mixed models, the change in fit has a likelihood ratio
test, and the changes in *R*^2^ if the table shows them.

Random effects have no tests, so their text is the value in the table: a
standard deviation (`"SD"`) or a correlation (`"r"`), or, with
`random_scale = "variance"`, a variance (`"Var"`) or a covariance
(`"Cov"`). They are named by their cluster and term (e.g.,
`c("Subject", "Days")`, `c("Subject", "(Intercept)")`, or, for a
correlation, `c("Subject", "(Intercept)~Days")`), because the name of a
term alone is its fixed effect. The cluster alone is enough if it has
one random effect, and `"Residual"` is the residual. The part of a
`glmmTMB` model, if needed, comes before the cluster, and the name of a
model in a list comes first (e.g., `c("Model 2", "Subject", "Days")`).
The residual correlations and variance functions of
[`nlme::lme()`](https://rdrr.io/pkg/nlme/man/lme.html) models are not
available.

In an
[`apa_htest()`](https://wjschne.github.io/apa7/reference/apa_htest.md)
table of several kinds of tests, a variable with more than one test is
named after its test, either as in the `test` argument (e.g.,
`c("chisq", "cyl")`) or as shown in the table.

In
[`apa_agreement()`](https://wjschne.github.io/apa7/reference/apa_agreement.md)
tables, a rated variable is named as in `ratings` or in the table. Its
results are \\\kappa\\ (`"kappa"`) or the ICC (`"ICC"`) and `"CI"`, and
`"Agreement"` is the percentage of agreement.

In
[`apa_reliability()`](https://wjschne.github.io/apa7/reference/apa_reliability.md)
tables, the results are those of the scales, not of the items. A scale
is named as in `scales` or in the table, and it also has `"M"`, `"SD"`,
`"k"` (the number of items), `"omega"`, and `"mean_r"` (the mean
inter-item correlation).

In
[`apa_loadings()`](https://wjschne.github.io/apa7/reference/apa_loadings.md)
tables, a loading is named by its factor and its item (e.g.,
`c("MR1", "A2")`), in either order. The item alone is enough if it loads
on one factor in a confirmatory model. In multiple-group models, the
group comes first (e.g., `c("Pasteur", "visual", "x1")`). Loadings that
the table leaves blank because they are small are available, too.

The values are stored when the table is made. Filtering rows or removing
columns does not change them, and neither do edits of the table's cells.
Tables of other models and tables with added rows are not supported and
give an error.

## Examples

``` r
fit <- lm(mpg ~ wt * factor(cyl), data = mtcars)
tbl <- apa_parameters(fit)
apa_text(tbl, "wt")
#> [1] "*B* = −5.65, 95% CI [−8.44, −2.85], *t*(26) = −4.15, *p* < .001"
apa_text(tbl, "wt", statistics = c("Std_Coefficient", "p"))
#> [1] "&beta; = −.92, *p* < .001"

# In the text of a Quarto or R Markdown document:
# Heavier cars had lower mileage, `r apa_text(tbl, "wt")`.

apa_anova(fit) |>
  apa_text("wt")
#> [1] "*F*(1, 26) = 141.39, *p* < .001, *&eta;*^2^~p~ = .84"

# A table with one result does not need a row
apa_htest(mtcars, mpg ~ am) |>
  apa_text()
#> [1] "*t*(18.33) = −3.77, *p* = .001, Cohen's *d* = −1.41, 95% CI [−2.26, −0.53]"

apa_pairwise(mtcars, mpg ~ cyl) |>
  apa_text("4 - 6")
#> [1] "difference = 6.92, 95% CI [3.75, 10.09], *t*(12.96) = 4.72, *p* < .001, Cohen's *d* = 2.07, 95% CI [0.88, 3.21]"

# Model fit, and its change from the previous model
apa_text(apa_performance(fit))
#> [1] "*R*^2^ = .86, *F*(5, 26) = 32.36, *p* < .001"
apa_performance_comparison(lm(mpg ~ wt, data = mtcars), fit) |>
  apa_text()
#> [1] "&Delta;*R*^2^ = .11, *F*(4, 26) = 5.11, *p* = .004"

# A coefficient and the change in fit, from a table of several models
steps <- list(lm(mpg ~ wt, data = mtcars), lm(mpg ~ wt + hp, data = mtcars))
tbl_steps <- apa_parameters(steps)
apa_text(tbl_steps, c("Model 2", "wt"))
#> [1] "*B* = −3.88, 95% CI [−5.17, −2.58], *t*(29) = −6.13, *p* < .001"
apa_text(tbl_steps, "Model 2")
#> [1] "&Delta;*R*^2^ = .07, *F*(1, 29) = 12.38, *p* = .001"

# An outcome category and a variable, from a multinomial model
nnet::multinom(gear ~ wt, data = mtcars, trace = FALSE) |>
  apa_parameters() |>
  apa_text(c("4", "wt"), statistics = c("Exp_Coefficient", "z", "p"))
#> [1] "*OR* = 0.03, *z* = −2.52, *p* = .01"

# A smooth term of an additive model
mgcv::gam(mpg ~ s(wt) + hp, data = mtcars) |>
  apa_parameters() |>
  apa_text("s(wt)")
#> [1] "*edf* = 2.26, *F* = 21.20, *p* < .001"

# A random effect, named by its cluster and term
# \donttest{
if (requireNamespace("lme4", quietly = TRUE) &&
    requireNamespace("pbkrtest", quietly = TRUE)) {
  lme4::lmer(Reaction ~ Days + (Days | Subject), data = lme4::sleepstudy) |>
    apa_parameters() |>
    apa_text(c("Subject", "Days"))
}
#> [1] "*SD* = 5.92"
# }

# The reliability of a scale
apa_reliability(psych::bfi, scales = list(Neuroticism = N1:N5)) |>
  apa_text("Neuroticism")
#> [1] "&alpha; = .81, 95% CI [.80, .82]"

# The correlation of two variables
apa_cor(mtcars[, c("mpg", "wt", "hp")]) |>
  apa_text(c("mpg", "wt"))
#> [1] "*r*(30) = −.87, *p* < .001, 95% CI [−.93, −.74]"
```
