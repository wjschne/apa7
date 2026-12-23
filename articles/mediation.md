# Mediation

``` r

library(apa7)
library(lavaan)
apa7_defaults(font_family = "Open Sans", line_spacing = 1.5)
```

A mediation analysis asks whether a treatment affects an outcome through
a mediator. apa7 makes tables for two common ways of estimating
mediation:

| Approach | Package | Use it when |
|----|----|----|
| Causal mediation analysis | mediation (`mediate`) | The mediator and outcome models are regressions of any kind (e.g., logistic), or the treatment interacts with the mediator |
| Defined parameters of a structural equation model | lavaan (`:=`) | The variables are latent, or there are several mediators or outcomes in one model |

Both are shown here with the same data, so that their results can be
compared.

## Data

In the JOBS II study, unemployed workers were randomly assigned to a
job-search skills workshop or to a control condition. The `jobs` data in
the mediation package has, for 899 participants, the treatment (`treat`:
1 for the workshop, 0 for the control condition), job-search
self-efficacy after the workshop (`job_seek`), depressive symptoms six
months later (`depress2`), and covariates (economic hardship, sex, and
age). Did the workshop reduce depression by raising job-search
self-efficacy?

``` r

data(jobs, package = "mediation")

job_labels <- c(
  treat = "Workshop",
  job_seek = "Job-search self-efficacy",
  depress2 = "Depression",
  econ_hard = "Economic hardship",
  sex = "Sex",
  age = "Age"
)
```

The labels name the variables in the tables and notes (see [variable
labels](https://wjschne.github.io/apa7/articles/apa7.html#variable-labels)).

## Causal Mediation Analysis

The mediation package ([Tingley et al.,
2014](#ref-tingleyMediationPackageCausal2014)) estimates the effects
defined by Imai et al. ([2010](#ref-imaiGeneralApproachCausal2010)) from
two models: one for the mediator and one for the outcome. `mediate`
simulates the effects from these models, here 1,000 times:

``` r

fit_mediator <- lm(job_seek ~ treat + econ_hard + sex + age, data = jobs)
fit_outcome <- lm(depress2 ~ treat + job_seek + econ_hard + sex + age, data = jobs)

set.seed(1)
med <- mediation::mediate(
  fit_mediator,
  fit_outcome,
  treat = "treat",
  mediator = "job_seek",
  sims = 1000
)
```

`apa_parameters` shows the indirect effect (the average causal mediation
effect, or ACME), the direct effect (the average direct effect, or ADE),
the total effect, and the proportion of the total effect that is
mediated, each with its confidence interval and *p*-value:

``` r

apa_parameters(med, labels = job_labels) |>
  apa_flextable(note = TRUE)
```

| Variable | Effect | 95% CI | p |
|----|----|----|----|
| Indirect effect | −0.02 | \[−0.04, 0.01\] | .21 |
| Direct effect | −0.04 | \[−0.12, 0.04\] | .38 |
| Total effect | −0.05 | \[−0.14, 0.03\] | .24 |
| Proportion mediated |  0.22 | \[−1.94, 2.84\] | .34 |
| Note. Effects are from a causal mediation analysis ([Imai](#ref-imaiGeneralApproachCausal2010)[ ](#ref-imaiGeneralApproachCausal2010)[et](#ref-imaiGeneralApproachCausal2010)[ ](#ref-imaiGeneralApproachCausal2010)[al.,](#ref-imaiGeneralApproachCausal2010)[ ](#ref-imaiGeneralApproachCausal2010)[2010](#ref-imaiGeneralApproachCausal2010); [Tingley](#ref-tingleyMediationPackageCausal2014)[ ](#ref-tingleyMediationPackageCausal2014)[et](#ref-tingleyMediationPackageCausal2014)[ ](#ref-tingleyMediationPackageCausal2014)[al.,](#ref-tingleyMediationPackageCausal2014)[ ](#ref-tingleyMediationPackageCausal2014)[2014](#ref-tingleyMediationPackageCausal2014)) of the effect of Workshop on Depression through Job-search self-efficacy, comparing Workshop = 1 with 0. The indirect effect is the average causal mediation effect (ACME), and the direct effect is the average direct effect (ADE). Confidence intervals are quasi-Bayesian intervals (1,000 simulations), and p-values are from the same simulations. N = 899. CI = confidence interval. |  |  |  |

Table 1

Causal Mediation Analysis of the Effect of the Workshop on Depression

The workshop lowered depression slightly, partly through higher
job-search self-efficacy, but neither the indirect nor the direct effect
was significant. The note names the variables, the treatment and control
values compared, and how the intervals were computed. With `boot = TRUE`
in `mediate`, the intervals are bootstrap intervals (percentile, or
bias-corrected and accelerated with `boot.ci.type = "bca"`), and the
note says so.

### Sensitivity analysis

The indirect effect is a causal effect only if no unmeasured variable
confounds the mediator and the outcome. Randomization rules out
confounding of the treatment, but not of the mediator: people with high
job-search self-efficacy might be less depressed for other reasons.
`medsens` asks how strong such a confounder would have to be for the
indirect effect to be 0, and `apa_parameters` reports the values at
which it would be:

``` r

set.seed(1)
sens <- mediation::medsens(med, rho.by = 0.1, effect.type = "both")

apa_parameters(sens) |>
  apa_flextable(note = TRUE)
```

| Effect | ρ | Residual R2 product | Total R2 product |
|----|----|----|----|
| Indirect effect (ACME) | −.30 | .09 | .08 |
| Direct effect (ADE) |  .60 | .36 | .31 |
| Note. Values are those at which the effect would be 0 if an unmeasured variable confounded the mediator and the outcome ([Imai](#ref-imaiGeneralApproachCausal2010)[ ](#ref-imaiGeneralApproachCausal2010)[et](#ref-imaiGeneralApproachCausal2010)[ ](#ref-imaiGeneralApproachCausal2010)[al.,](#ref-imaiGeneralApproachCausal2010)[ ](#ref-imaiGeneralApproachCausal2010)[2010](#ref-imaiGeneralApproachCausal2010)). ρ = correlation between the residuals of the mediator and outcome models; residual R2 product = product of the proportions of the residual variance of the mediator and of the outcome that the confounder would explain; total R2 product = product of the proportions of their total variance. The values were found on a grid of ρ in steps of .1. |  |  |  |

Table 2

Sensitivity of the Indirect and Direct Effects to Unmeasured Confounding

The indirect effect would be 0 if the residuals of the mediator and
outcome models were correlated at *ρ* = −.30, that is, if an unmeasured
confounder explained, for example, 30% of the residual variance of both
job-search self-efficacy and depression (.30 × .30 = .09). Larger values
mean that an effect is more robust to confounding. Since the indirect
effect here was not significant to begin with, the analysis matters most
for effects that are.

When the outcome model is not linear (e.g., a logistic regression of
whether participants found work), or when the treatment interacts with
the mediator (`mediate(..., INT = TRUE)` with a `treat:job_seek` term in
the outcome model), the indirect and direct effects differ between the
treatment and control conditions. The table then shows the effects
averaged over the conditions, and `conditions = "separate"` shows them
for each condition:

``` r

fit_work <- glm(work1 ~ treat + job_seek + econ_hard + sex + age,
                data = jobs, family = binomial)

set.seed(1)
med_work <- mediation::mediate(
  fit_mediator,
  fit_work,
  treat = "treat",
  mediator = "job_seek",
  sims = 1000
)

apa_parameters(
  med_work,
  conditions = "separate",
  labels = c(job_labels, work1 = "Finding work")
) |>
  apa_flextable(note = TRUE)
```

| Variable | Effect | 95% CI | p |
|----|----|----|----|
| Indirect effect (control) | 0.00 | \[ 0.00, 0.01\] | .24 |
| Indirect effect (treatment) | 0.00 | \[ 0.00, 0.01\] | .24 |
| Direct effect (control) | 0.05 | \[−0.01, 0.11\] | .11 |
| Direct effect (treatment) | 0.05 | \[−0.01, 0.11\] | .11 |
| Total effect | 0.06 | \[−0.01, 0.12\] | .09 |
| Proportion mediated (control) | 0.04 | \[−0.28, 0.37\] | .31 |
| Proportion mediated (treatment) | 0.04 | \[−0.28, 0.37\] | .31 |
| Note. Effects are from a causal mediation analysis ([Imai](#ref-imaiGeneralApproachCausal2010)[ ](#ref-imaiGeneralApproachCausal2010)[et](#ref-imaiGeneralApproachCausal2010)[ ](#ref-imaiGeneralApproachCausal2010)[al.,](#ref-imaiGeneralApproachCausal2010)[ ](#ref-imaiGeneralApproachCausal2010)[2010](#ref-imaiGeneralApproachCausal2010); [Tingley](#ref-tingleyMediationPackageCausal2014)[ ](#ref-tingleyMediationPackageCausal2014)[et](#ref-tingleyMediationPackageCausal2014)[ ](#ref-tingleyMediationPackageCausal2014)[al.,](#ref-tingleyMediationPackageCausal2014)[ ](#ref-tingleyMediationPackageCausal2014)[2014](#ref-tingleyMediationPackageCausal2014)) of the effect of Workshop on Finding work through Job-search self-efficacy, comparing Workshop = 1 with 0. The indirect effect is the average causal mediation effect (ACME), and the direct effect is the average direct effect (ADE). The indirect and direct effects differ between the treatment and control conditions and are shown for each. Confidence intervals are quasi-Bayesian intervals (1,000 simulations), and p-values are from the same simulations. N = 899. CI = confidence interval. |  |  |  |

Table 3

Causal Mediation Analysis of the Effect of the Workshop on Finding Work

The effects of a logistic outcome model are differences in the
probability of finding work.

## Mediation in a Structural Equation Model

In a structural equation model, the paths are labeled (`a` from the
treatment to the mediator, `b` from the mediator to the outcome, and `c`
for the direct effect), and `:=` defines the indirect effect (`a * b`)
and the total effect (`c + a * b`) from them. Because the product
`a * b` is not normally distributed, its interval is usually computed by
bootstrapping:

``` r

model_med <- "
  job_seek ~ a * treat + econ_hard + sex + age
  depress2 ~ c * treat + b * job_seek + econ_hard + sex + age

  indirect := a * b
  total := c + a * b
"
set.seed(1)
fit_med <- sem(model_med, data = jobs, se = "bootstrap", bootstrap = 1000)
```

The unstandardized estimates, with their percentile bootstrap intervals,
are on the same scale as those of `mediate`:

``` r

apa_parameters(
  fit_med,
  standardize = FALSE,
  predictor_parameters = c("Parameter", "Coefficient", "SE", "CI", "p"),
  labels = job_labels
) |>
  apa_flextable(note = TRUE)
```

| Variable | B | SE | 95% CI | p |
|----|----|----|----|----|
| Regressions |  |  |  |  |
|  Job-search self-efficacy ← Workshop |  0.07 | 0.05 | \[−0.03,  0.17\] |  .18  |
|  Job-search self-efficacy ← Economic hardship |  0.05 | 0.03 | \[ 0.00,  0.10\] |  .04  |
|  Job-search self-efficacy ← Sex | −0.01 | 0.05 | \[−0.10,  0.08\] |  .87  |
|  Job-search self-efficacy ← Age |  0.00 | 0.00 | \[ 0.00,  0.01\] |  .06  |
|  Depression ← Workshop | −0.04 | 0.04 | \[−0.13,  0.04\] |  .35  |
|  Depression ← Job-search self-efficacy | −0.24 | 0.03 | \[−0.30, −0.18\] | \<.001 |
|  Depression ← Economic hardship |  0.15 | 0.02 | \[ 0.11,  0.19\] | \<.001 |
|  Depression ← Sex |  0.11 | 0.04 | \[ 0.03,  0.19\] |  .009 |
|  Depression ← Age |  0.00 | 0.00 | \[ 0.00,  0.00\] |  .73  |
| Covariances |  |  |  |  |
|  Workshop ↔ Economic hardship |  0.00 |  |  |  |
|  Workshop ↔ Sex | −0.01 |  |  |  |
|  Workshop ↔ Age |  0.08 |  |  |  |
|  Economic hardship ↔ Sex | −0.03 |  |  |  |
|  Economic hardship ↔ Age |  0.00 |  |  |  |
|  Sex ↔ Age |  0.15 |  |  |  |
| Defined parameters |  |  |  |  |
|  Indirect | −0.02 | 0.01 | \[−0.04,  0.01\] |  .20  |
|  Total | −0.06 | 0.05 | \[−0.14,  0.03\] |  .22  |
| Note. N = 899. Estimation used maximum likelihood (ML). Standard errors are based on 1,000 bootstrap samples, and confidence intervals are bootstrap percentile intervals. CI = confidence interval. |  |  |  |  |

Table 4

Structural Equation Model of the Effect of the Workshop on Depression

The indirect and total effects under “Defined parameters”, and the
direct effect (Depression ← Workshop, path `c`), match those of the
causal mediation analysis, as they should for linear models without a
treatment-by-mediator interaction (their intervals differ slightly
because they come from different simulations). The structural equation
model also extends to latent variables, several mediators, and several
outcomes; the [structural equation model
article](https://wjschne.github.io/apa7/articles/lavaan.html#structural-equation-models)
has an example in which the treatment, the mediator, and the outcome are
all latent variables. Causal mediation analysis extends instead to
mediator and outcome models of other kinds, such as the logistic
regression above.

## References

Imai, K., Keele, L., & Tingley, D. (2010). A general approach to causal
mediation analysis. *Psychological Methods*, *15*(4), 309–334.
<https://doi.org/10.1037/a0020761>

Tingley, D., Yamamoto, T., Hirose, K., Keele, L., & Imai, K. (2014).
mediation: R package for causal mediation analysis. *Journal of
Statistical Software*, *59*(5), 1–38.
<https://doi.org/10.18637/jss.v059.i05>
