# Propensity Scores: Covariate Balance and Weighted Models

``` r

library(apa7)
library(WeightIt)
library(MatchIt)
library(marginaleffects)
library(dplyr)
apa7_defaults(font_family = "Open Sans", line_spacing = 1.5)
```

When people choose a program rather than being assigned to it at random,
those who join usually differ from those who do not, so comparing their
outcomes does not show what the program did. Weighting and matching make
the groups similar on the variables that were measured, the covariates.
A report of such a study has two main tables:

| Table                                                | Function         |
|------------------------------------------------------|------------------|
| Were the groups similar after weighting or matching? | `apa_balance`    |
| What was the effect of the treatment?                | `apa_parameters` |

The weights come from the
[WeightIt](https://ngreifer.github.io/WeightIt/) package, the matches
from [MatchIt](https://kosukeimai.github.io/MatchIt/) ([Ho et al.,
2011](#ref-hoMatchItNonparametricPreprocessing2011)), and the measures
of balance from [cobalt](https://ngreifer.github.io/cobalt/). Weighting
and matching can only balance what was measured: if the groups differ in
some other way that affects the outcome, the estimate is still biased.

## The Data

The `lalonde` data in cobalt combine people who took part in a job
training program in the 1970s with a comparison group from a national
survey ([Dehejia & Wahba,
1999](#ref-dehejiaCausalEffectsNonexperimental1999)). Did training raise
earnings?

``` r

data("lalonde", package = "cobalt")

d_training <- lalonde |>
  transmute(
    training = treat,
    age,
    education = educ,
    race = factor(race,
                  levels = c("white", "black", "hispan"),
                  labels = c("White", "Black", "Hispanic")),
    married,
    earnings_1974 = re74 / 1000,
    earnings_1975 = re75 / 1000,
    earnings_1978 = re78 / 1000,
    employed_1978 = as.numeric(re78 > 0)
  )

apa7_defaults(labels = c(
  training = "Job training",
  education = "Years of education",
  earnings_1974 = "Earnings in 1974 ($1,000s)",
  earnings_1975 = "Earnings in 1975 ($1,000s)"
))
```

Without any adjustment, the people who were trained earned about \$635
*less* in 1978 than the comparison group. They also differed from it
before the training.

## Covariate Balance

Entropy balancing ([Hainmueller,
2012](#ref-hainmuellerEntropyBalancingCausal2012)) finds weights that
make the covariates of the comparison group resemble those of the
trained group. The estimand `"ATT"` is the average effect of training on
the people who were trained:

``` r

w_training <- weightit(
  training ~ age + education + race + married + earnings_1974 + earnings_1975,
  data = d_training,
  method = "ebal",
  estimand = "ATT"
)

apa_balance(w_training) |>
  apa_flextable(note = TRUE)
```

| Variable | Before weighting |  |  |  | After weighting |  |
|----|----|----|----|----|----|----|
|  | Treated M | Control M | SMD |  | Control M | SMD |
| Age | 25.82 | 28.03 | −0.31 |  | 25.82 | 0.00 |
| Years of education | 10.35 | 10.24 |  0.05 |  | 10.35 | 0.00 |
| Race |  |  |  |  |  |  |
| White |   .10 |   .66 | −1.88 |  |   .10 | 0.00 |
| Black |   .84 |   .20 |  1.76 |  |   .84 | 0.00 |
| Hispanic |   .06 |   .14 | −0.35 |  |   .06 | 0.00 |
| Married |   .19 |   .51 | −0.83 |  |   .19 | 0.00 |
| Earnings in 1974 (\$1,000s) |  2.10 |  5.62 | −0.72 |  |  2.10 | 0.00 |
| Earnings in 1975 (\$1,000s) |  1.53 |  2.47 | −0.29 |  |  1.53 | 0.00 |
| Note. Cases were weighted with entropy balancing ([Hainmueller,](#ref-hainmuellerEntropyBalancingCausal2012)[ ](#ref-hainmuellerEntropyBalancingCausal2012)[2012](#ref-hainmuellerEntropyBalancingCausal2012)) in WeightIt ([Greifer,](#ref-greiferWeightItWeightingCovariate2026)[ ](#ref-greiferWeightItWeightingCovariate2026)[2026](#ref-greiferWeightItWeightingCovariate2026)) to estimate the average treatment effect in the treated (ATT). Mean differences (Treated minus Control) are divided by the standard deviation of the Treated group before weighting. Means of binary variables are proportions. The means of the Treated group are the same before and after weighting. N = 614 (Treated: n = 185; Control: n = 429). The effective sample sizes after weighting are 185.0 (Treated) and 104.7 (Control). SMD = standardized mean difference. |  |  |  |  |  |  |

Table 1

Covariate Balance Before and After Weighting

Before weighting, the trained group was younger, had earned less, and
was much more likely to be Black and less likely to be married. After
weighting, the means of the two groups are the same. The price is
precision: the 429 people in the comparison group now carry about as
much information as 105 unweighted people would, which is their
effective sample size.

A standardized mean difference (*SMD*) is a difference between means
divided by a standard deviation, so that covariates on different scales
can be compared. Absolute values below 0.10 are often considered
balanced ([Austin, 2009](#ref-austinBalanceDiagnosticsComparing2009)),
but no value is right for every study, so the table does not mark any.

Entropy balancing equates means by design, so for this method the means
say little about whether the weights worked. The groups can still have
different distributions, which the variance ratio (*VR*, 1 when
variances are equal) and the Kolmogorov–Smirnov statistic (*KS*, 0 when
distributions are the same) show:

``` r

apa_balance(w_training, statistics = c("vr", "ks"), means = FALSE) |>
  apa_flextable(note = TRUE)
```

| Variable | Before weighting |  |  | After weighting |  |
|----|----|----|----|----|----|
|  | VR | KS |  | VR | KS |
| Age | 0.44 | .16 |  | 0.42 | .26 |
| Years of education | 0.50 | .11 |  | 0.55 | .10 |
| Race |  |  |  |  |  |
| White |  | .56 |  |  | .00 |
| Black |  | .64 |  |  | .00 |
| Hispanic |  | .08 |  |  | .00 |
| Married |  | .32 |  |  | .00 |
| Earnings in 1974 (\$1,000s) | 0.52 | .45 |  | 1.40 | .24 |
| Earnings in 1975 (\$1,000s) | 0.96 | .29 |  | 1.30 | .12 |
| Note. Cases were weighted with entropy balancing ([Hainmueller,](#ref-hainmuellerEntropyBalancingCausal2012)[ ](#ref-hainmuellerEntropyBalancingCausal2012)[2012](#ref-hainmuellerEntropyBalancingCausal2012)) in WeightIt ([Greifer,](#ref-greiferWeightItWeightingCovariate2026)[ ](#ref-greiferWeightItWeightingCovariate2026)[2026](#ref-greiferWeightItWeightingCovariate2026)) to estimate the average treatment effect in the treated (ATT). Variance ratios are the variance of Treated divided by that of Control. N = 614 (Treated: n = 185; Control: n = 429). The effective sample sizes after weighting are 185.0 (Treated) and 104.7 (Control). VR = ratio of variances; KS = Kolmogorov–Smirnov statistic. |  |  |  |  |  |

Table 2

Variance Ratios and Kolmogorov–Smirnov Statistics

The variance of age in the trained group is still less than half of that
in the comparison group.

## The Treatment Effect

The outcome model is fit with the weights.
[`lm_weightit()`](https://ngreifer.github.io/WeightIt/reference/glm_weightit.html)
gives standard errors that account for the fact that the weights were
estimated. Including the covariates in the model, too, can make the
estimate more precise and less sensitive to remaining imbalance:

``` r

fit_earnings <- lm_weightit(
  earnings_1978 ~ training + age + education + race + married +
    earnings_1974 + earnings_1975,
  data = d_training,
  weightit = w_training
)

apa_parameters(fit_earnings) |>
  apa_flextable(note = TRUE)
```

| Variable | B | SE | z | p |
|----|----|----|----|----|
| Constant |  0.81 | 2.26 |  0.36 | .72  |
| Job training |  1.31 | 0.78 |  1.68 | .09  |
| Age | −0.02 | 0.04 | −0.59 | .56  |
| Years of education |  0.49 | 0.15 |  3.23 | .001 |
| Race–Black | −1.14 | 0.83 | −1.37 | .17  |
| Race–Hispanic |  0.32 | 1.43 |  0.22 | .82  |
| Married |  0.54 | 0.98 |  0.55 | .58  |
| Earnings in 1974 (\$1,000s) |  0.03 | 0.16 |  0.22 | .83  |
| Earnings in 1975 (\$1,000s) |  0.33 | 0.16 |  2.12 | .03  |
| Note. Cases were weighted with entropy balancing ([Hainmueller,](#ref-hainmuellerEntropyBalancingCausal2012)[ ](#ref-hainmuellerEntropyBalancingCausal2012)[2012](#ref-hainmuellerEntropyBalancingCausal2012)) in WeightIt ([Greifer,](#ref-greiferWeightItWeightingCovariate2026)[ ](#ref-greiferWeightItWeightingCovariate2026)[2026](#ref-greiferWeightItWeightingCovariate2026)) to estimate the average treatment effect in the treated (ATT). Standard errors are asymptotic and account for the estimation of the weights. Coefficients of covariates adjust the treatment effect and should not be interpreted as causal effects. N = 614. |  |  |  |  |

Table 3

Effect of Job Training on Earnings in 1978

As the note says, only the coefficient of training estimates a causal
effect. The model is not designed to say what would happen if, for
example, someone had more education. If the other rows would distract
readers, leave them out with `covariates = FALSE`:

``` r

tbl_earnings <- apa_parameters(fit_earnings, covariates = FALSE)

apa_flextable(tbl_earnings, note = TRUE)
```

| Variable | B | SE | z | p |
|----|----|----|----|----|
| Constant | 0.81 | 2.26 | 0.36 | .72 |
| Job training | 1.31 | 0.78 | 1.68 | .09 |
| Note. Cases were weighted with entropy balancing ([Hainmueller,](#ref-hainmuellerEntropyBalancingCausal2012)[ ](#ref-hainmuellerEntropyBalancingCausal2012)[2012](#ref-hainmuellerEntropyBalancingCausal2012)) in WeightIt ([Greifer,](#ref-greiferWeightItWeightingCovariate2026)[ ](#ref-greiferWeightItWeightingCovariate2026)[2026](#ref-greiferWeightItWeightingCovariate2026)) to estimate the average treatment effect in the treated (ATT). Standard errors are asymptotic and account for the estimation of the weights. Coefficients of covariates are not shown. N = 614. |  |  |  |  |

Table 4

Effect of Job Training on Earnings in 1978, Without the Covariates

[`apa_text()`](https://wjschne.github.io/apa7/reference/apa_text.md)
writes the result in a sentence. Training was followed by earnings about
\$1,309 higher, but the estimate is imprecise, and the data are also
compatible with no effect, *B* = 1.31, 95% CI \[−0.22, 2.84\],
*z* = 1.68, *p* = .09.

## Binary Outcomes

[`glm_weightit()`](https://ngreifer.github.io/WeightIt/reference/glm_weightit.html)
fits logistic and other generalized linear models. Were the people who
were trained more likely to have any earnings in 1978?

``` r

fit_employed <- glm_weightit(
  employed_1978 ~ training + age + education + race + married +
    earnings_1974 + earnings_1975,
  data = d_training,
  weightit = w_training,
  family = binomial
)

apa_parameters(fit_employed, covariates = FALSE) |>
  apa_flextable(note = TRUE)
```

| Variable | B | SE | OR | z | p |
|----|----|----|----|----|----|
| Constant | 1.57 | 0.86 | 4.78 | 1.83 | .07 |
| Job training | 0.20 | 0.28 | 1.23 | 0.72 | .47 |
| Note. Cases were weighted with entropy balancing ([Hainmueller,](#ref-hainmuellerEntropyBalancingCausal2012)[ ](#ref-hainmuellerEntropyBalancingCausal2012)[2012](#ref-hainmuellerEntropyBalancingCausal2012)) in WeightIt ([Greifer,](#ref-greiferWeightItWeightingCovariate2026)[ ](#ref-greiferWeightItWeightingCovariate2026)[2026](#ref-greiferWeightItWeightingCovariate2026)) to estimate the average treatment effect in the treated (ATT). Standard errors are asymptotic and account for the estimation of the weights. Coefficients of covariates are not shown. N = 614. OR = odds ratio. |  |  |  |  |  |

Table 5

Effect of Job Training on Employment in 1978

This odds ratio compares people with the same values of the covariates.
It is not the odds ratio for the group as a whole, even when the model
is right, and most readers find odds hard to interpret. The average
difference in probability is easier to explain. The marginaleffects
package computes it, and `newdata` averages it over the people who were
trained, to match the estimand:

``` r

avg_comparisons(
  fit_employed,
  variables = "training",
  newdata = filter(d_training, training == 1)
) |>
  apa_contrasts() |>
  apa_flextable(note = TRUE)
```

| Job training | Difference | SE | 95% CI | z | p |
|----|----|----|----|----|----|
| 1 − 0 | .04 | .05 | \[−.07, .14\] | 0.71 | .48 |
| Note. Values are average differences in the predicted probability of Employed 1978 (the first value minus the second). Estimates were computed for each case and then averaged over the 185 selected cases. N = 614. CI = confidence interval. |  |  |  |  |  |

Table 6

Difference in the Probability of Employment in 1978

See [*Average Slopes, Risk Ratios, and Predictions From
marginaleffects*](https://wjschne.github.io/apa7/articles/marginaleffects.md)
for risk ratios and other quantities.

## Matching

[`apa_balance()`](https://wjschne.github.io/apa7/reference/apa_balance.md)
makes the same table for matched groups. Here each person who was
trained is matched with one person from the comparison group whose
propensity score is close, within 0.2 standard deviations:

``` r

m_training <- matchit(
  training ~ age + education + race + married + earnings_1974 + earnings_1975,
  data = d_training,
  caliper = 0.2
)

apa_balance(m_training) |>
  apa_flextable(note = TRUE)
```

| Variable | Before matching |  |  |  | After matching |  |  |
|----|----|----|----|----|----|----|----|
|  | Treated M | Control M | SMD |  | Treated M | Control M | SMD |
| Propensity score |   .57 |   .18 |  1.80 |  |   .53 |   .50 |  0.15 |
| Age | 25.82 | 28.03 | −0.31 |  | 27.38 | 26.92 |  0.06 |
| Years of education | 10.35 | 10.24 |  0.05 |  | 10.75 | 10.23 |  0.26 |
| Race |  |  |  |  |  |  |  |
| White |   .10 |   .66 | −1.88 |  |   .16 |   .16 | −0.03 |
| Black |   .84 |   .20 |  1.76 |  |   .75 |   .74 |  0.02 |
| Hispanic |   .06 |   .14 | −0.35 |  |   .09 |   .09 |  0.00 |
| Married |   .19 |   .51 | −0.83 |  |   .20 |   .27 | −0.18 |
| Earnings in 1974 (\$1,000s) |  2.10 |  5.62 | −0.72 |  |  2.33 |  2.69 | −0.07 |
| Earnings in 1975 (\$1,000s) |  1.53 |  2.47 | −0.29 |  |  1.72 |  1.82 | −0.03 |
| Note. Cases were matched by 1:1 nearest neighbor matching without replacement on propensity scores ([Rosenbaum](#ref-rosenbaumCentralRolePropensity1983)[ ](#ref-rosenbaumCentralRolePropensity1983)[&](#ref-rosenbaumCentralRolePropensity1983)[ ](#ref-rosenbaumCentralRolePropensity1983)[Rubin,](#ref-rosenbaumCentralRolePropensity1983)[ ](#ref-rosenbaumCentralRolePropensity1983)[1983](#ref-rosenbaumCentralRolePropensity1983)) from a generalized linear model in MatchIt ([Ho](#ref-hoMatchItNonparametricPreprocessing2011)[ ](#ref-hoMatchItNonparametricPreprocessing2011)[et](#ref-hoMatchItNonparametricPreprocessing2011)[ ](#ref-hoMatchItNonparametricPreprocessing2011)[al.,](#ref-hoMatchItNonparametricPreprocessing2011)[ ](#ref-hoMatchItNonparametricPreprocessing2011)[2011](#ref-hoMatchItNonparametricPreprocessing2011)) to estimate the average treatment effect in the treated (ATT). Matched cases differ by no more than 0.2 standard deviations in propensity scores. Mean differences (Treated minus Control) are divided by the standard deviation of the Treated group before matching. Means of binary variables are proportions. N = 614 (Treated: n = 185; Control: n = 429). After matching, 232 cases remain (Treated: n = 116; Control: n = 116). Of the 185 cases in the Treated group, 69 are unmatched, so effects estimated from this sample are those for the matched cases of that group. SMD = standardized mean difference. |  |  |  |  |  |  |  |

Table 7

Covariate Balance Before and After Matching

The groups are more alike than before on most covariates, but not on all
of them: marriage still differs, and education, which was similar before
matching (*SMD* = 0.05), now differs more (*SMD* = 0.26). The note also
shows a cost: 69 of the 185 people who were trained had no close match
and were dropped. The estimate from the matched data is therefore about
the people who could be matched, not about everyone who was trained.

Fit the outcome model to the matched data, with standard errors
clustered by matched pair:

``` r

d_matched <- match_data(m_training)

lm_weightit(
  earnings_1978 ~ training,
  data = d_matched,
  weights = weights,
  cluster = ~subclass
) |>
  apa_parameters(labels = c(subclass = "matched pair")) |>
  apa_flextable(note = TRUE)
```

| Variable | B | SE | z | p |
|----|----|----|----|----|
| Constant | 4.86 | 0.55 | 8.85 | \<.001 |
| Job training | 2.48 | 0.98 | 2.53 |  .01  |
| Note. Standard errors are cluster-robust, clustered by matched pair (116 clusters). N = 232. |  |  |  |  |

Table 8

Effect of Job Training on Earnings in 1978, in Matched Pairs

## Options and Limits

- **Standard errors** are chosen when the model is fit, not in the table
  (e.g., `lm_weightit(..., vcov = "BS")` for bootstrapped ones, or
  `cluster = ~school`). The note says which were used.
- **Several models** in a list are compared with Wald tests, as in
  WeightIt’s [`anova()`](https://rdrr.io/r/stats/anova.html), if they
  have the same weights. Models with different weights are shown without
  a test, and the note says so. There are no *R*² or *AIC* rows, because
  the weights are not part of the likelihood of the model.
- **Other outcomes:**
  [`ordinal_weightit()`](https://ngreifer.github.io/WeightIt/reference/ordinal_weightit.html),
  [`multinom_weightit()`](https://ngreifer.github.io/WeightIt/reference/multinom_weightit.html),
  and
  [`coxph_weightit()`](https://ngreifer.github.io/WeightIt/reference/coxph_weightit.html)
  models have the tables of ordinal, multinomial, and Cox regressions.
- **Other treatments:**
  [`apa_balance()`](https://wjschne.github.io/apa7/reference/apa_balance.md)
  shows the largest difference between any two groups for treatments
  with several groups, and correlations with the treatment for
  continuous treatments.
- **Binary covariates** have standardized differences like the other
  covariates. Set `binary = "raw"` for differences in proportions,
  cobalt’s default.
- **Not supported:** the balance of longitudinal weights
  ([`weightitMSM()`](https://ngreifer.github.io/WeightIt/reference/weightitMSM.html))
  and of weights or matches in multiply imputed data.

## References

Austin, P. C. (2009). Balance diagnostics for comparing the distribution
of baseline covariates between treatment groups in propensity-score
matched samples. *Statistics in Medicine*, *28*(25), 3083–3107.
<https://doi.org/10.1002/sim.3697>

Dehejia, R. H., & Wahba, S. (1999). Causal effects in nonexperimental
studies: Reevaluating the evaluation of training programs. *Journal of
the American Statistical Association*, *94*(448), 1053–1062.
<https://doi.org/10.1080/01621459.1999.10473858>

Greifer, N. (2026). *WeightIt: Weighting for covariate balance in
observational studies* (Version 2.2.0) \[Computer software\].
<https://doi.org/10.32614/CRAN.package.WeightIt>

Hainmueller, J. (2012). Entropy balancing for causal effects: A
multivariate reweighting method to produce balanced samples in
observational studies. *Political Analysis*, *20*(1), 25–46.
<https://doi.org/10.1093/pan/mpr025>

Ho, D. E., Imai, K., King, G., & Stuart, E. A. (2011). MatchIt:
Nonparametric preprocessing for parametric causal inference. *Journal of
Statistical Software*, *42*(8), 1–28.
<https://doi.org/10.18637/jss.v042.i08>

Rosenbaum, P. R., & Rubin, D. B. (1983). The central role of the
propensity score in observational studies for causal effects.
*Biometrika*, *70*(1), 41–55. <https://doi.org/10.1093/biomet/70.1.41>
