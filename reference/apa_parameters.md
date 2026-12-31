# format model parameters in APA style

format model parameters in APA style

## Usage

``` r
apa_parameters(
  fit,
  predictor_parameters = c("Coefficient", "SE", "Std_Coefficient", "t", "df_error", "p"),
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  t_with_df = TRUE,
  ...,
  labels = NULL
)

# S3 method for class 'glm'
apa_parameters(
  fit,
  predictor_parameters = c("Parameter", "Coefficient", "SE", "Exp_Coefficient", "t", "z",
    "df_error", "p"),
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  t_with_df = TRUE,
  exponentiate = NULL,
  equivalence = NULL,
  ...,
  labels = NULL
)

# S3 method for class 'aov'
apa_parameters(
  fit,
  predictor_parameters = NULL,
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  t_with_df = TRUE,
  ...,
  labels = NULL
)

# S3 method for class 'aovlist'
apa_parameters(
  fit,
  predictor_parameters = NULL,
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  t_with_df = TRUE,
  ...,
  labels = NULL
)

# S3 method for class 'afex_aov'
apa_parameters(
  fit,
  predictor_parameters = NULL,
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  t_with_df = TRUE,
  ...,
  labels = NULL
)

# S3 method for class 'mixed'
apa_parameters(
  fit,
  predictor_parameters = NULL,
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  t_with_df = TRUE,
  ...,
  labels = NULL
)

# S3 method for class 'stanreg'
apa_parameters(
  fit,
  predictor_parameters = c("Parameter", "Median", "Exp_Coefficient", "CI", "pd"),
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  t_with_df = TRUE,
  exponentiate = NULL,
  random = TRUE,
  effect_headings = TRUE,
  random_scale = c("sd", "variance"),
  ...,
  labels = NULL
)

# S3 method for class 'brmsfit'
apa_parameters(
  fit,
  predictor_parameters = c("Parameter", "Median", "Exp_Coefficient", "CI", "pd"),
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  t_with_df = TRUE,
  exponentiate = NULL,
  random = TRUE,
  effect_headings = TRUE,
  random_scale = c("sd", "variance"),
  ...,
  labels = NULL
)

# S3 method for class 'betareg'
apa_parameters(
  fit,
  predictor_parameters = c("Parameter", "Coefficient", "SE", "Exp_Coefficient", "z", "p"),
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  t_with_df = TRUE,
  exponentiate = NULL,
  component_headings = TRUE,
  ...,
  labels = NULL
)

# S3 method for class 'clmm'
apa_parameters(
  fit,
  predictor_parameters = c("Parameter", "Coefficient", "SE", "Exp_Coefficient", "z", "p"),
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  t_with_df = TRUE,
  exponentiate = NULL,
  thresholds = TRUE,
  random = TRUE,
  effect_headings = TRUE,
  random_scale = c("sd", "variance"),
  ...,
  labels = NULL
)

# S3 method for class 'coxme'
apa_parameters(
  fit,
  predictor_parameters = c("Parameter", "Coefficient", "SE", "Exp_Coefficient", "z", "p"),
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  t_with_df = TRUE,
  exponentiate = TRUE,
  random = TRUE,
  effect_headings = TRUE,
  random_scale = c("sd", "variance"),
  ...,
  labels = NULL
)

# S3 method for class 'lm_robust'
apa_parameters(
  fit,
  predictor_parameters = c("Parameter", "Coefficient", "SE", "Std_Coefficient", "t",
    "df_error", "p"),
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  t_with_df = TRUE,
  ci = getOption("apa7.ci", 0.95),
  ...,
  labels = NULL
)

# S3 method for class 'fixest'
apa_parameters(
  fit,
  predictor_parameters = c("Parameter", "Coefficient", "SE", "Exp_Coefficient", "t", "z",
    "df_error", "p"),
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  t_with_df = TRUE,
  exponentiate = NULL,
  stage = c("second", "first"),
  ...,
  labels = NULL
)

# S3 method for class 'fixest_multi'
apa_parameters(
  fit,
  predictor_parameters = NULL,
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  t_with_df = TRUE,
  ...,
  labels = NULL
)

# S3 method for class 'gam'
apa_parameters(
  fit,
  predictor_parameters = c("Parameter", "Coefficient", "SE", "Exp_Coefficient", "t", "z",
    "df_error", "edf", "F", "Chi2", "p"),
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  t_with_df = TRUE,
  exponentiate = NULL,
  terms = c("all", "parametric", "smooth"),
  ...,
  labels = NULL
)

# S3 method for class 'bam'
apa_parameters(
  fit,
  predictor_parameters = c("Parameter", "Coefficient", "SE", "Exp_Coefficient", "t", "z",
    "df_error", "edf", "F", "Chi2", "p"),
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  t_with_df = TRUE,
  exponentiate = NULL,
  terms = c("all", "parametric", "smooth"),
  ...,
  labels = NULL
)

# S3 method for class 'geeglm'
apa_parameters(
  fit,
  predictor_parameters = c("Parameter", "Coefficient", "SE", "Exp_Coefficient", "z", "p"),
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  t_with_df = TRUE,
  exponentiate = NULL,
  ci = getOption("apa7.ci", 0.95),
  correlation_rows = NULL,
  ...,
  labels = NULL
)

# S3 method for class 'gee'
apa_parameters(
  fit,
  predictor_parameters = c("Parameter", "Coefficient", "SE", "Exp_Coefficient", "z", "p"),
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  t_with_df = TRUE,
  exponentiate = NULL,
  ci = getOption("apa7.ci", 0.95),
  se = c("robust", "naive"),
  correlation_rows = NULL,
  ...,
  labels = NULL
)

# S3 method for class 'gls'
apa_parameters(
  fit,
  predictor_parameters = c("Parameter", "Coefficient", "SE", "t", "df_error", "p"),
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  t_with_df = TRUE,
  ...,
  labels = NULL
)

# S3 method for class 'ivreg'
apa_parameters(
  fit,
  predictor_parameters = c("Parameter", "Coefficient", "SE", "t", "df_error", "p"),
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  t_with_df = TRUE,
  stage = c("second", "first"),
  ...,
  labels = NULL
)

# S3 method for class 'lavaan'
apa_parameters(
  fit,
  predictor_parameters = NULL,
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  t_with_df = TRUE,
  standardize = TRUE,
  variances = FALSE,
  intercepts = FALSE,
  thresholds = FALSE,
  ci = getOption("apa7.ci", 0.95),
  groups = c("columns", "rows"),
  outcomes = c("rows", "columns"),
  component = NULL,
  ...,
  labels = NULL
)

# S3 method for class 'logistf'
apa_parameters(
  fit,
  predictor_parameters = c("Parameter", "Coefficient", "SE", "Exp_Coefficient", "Exp_CI",
    "Chi2", "p"),
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  t_with_df = TRUE,
  exponentiate = TRUE,
  ...,
  labels = NULL
)

# S3 method for class 'mediate'
apa_parameters(
  fit,
  predictor_parameters = c("Parameter", "Coefficient", "CI", "p"),
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  t_with_df = TRUE,
  conditions = c("average", "separate"),
  ...,
  labels = NULL
)

# S3 method for class 'medsens'
apa_parameters(
  fit,
  predictor_parameters = NULL,
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  t_with_df = TRUE,
  ...,
  labels = NULL
)

# S3 method for class 'rma'
apa_parameters(
  fit,
  predictor_parameters = c("Parameter", "Coefficient", "SE", "CI", "Exp_Coefficient",
    "z", "t", "df_error", "p"),
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  t_with_df = TRUE,
  studies = NULL,
  weights = TRUE,
  transform = TRUE,
  ...,
  labels = NULL
)

# S3 method for class 'mira'
apa_parameters(
  fit,
  predictor_parameters = c("Parameter", "Coefficient", "SE", "Exp_Coefficient", "t",
    "df_error", "p"),
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  t_with_df = TRUE,
  exponentiate = NULL,
  ci = getOption("apa7.ci", 0.95),
  random = TRUE,
  effect_headings = TRUE,
  random_scale = c("sd", "variance"),
  ci_method = NULL,
  ...,
  labels = NULL
)

# S3 method for class 'mipo'
apa_parameters(
  fit,
  predictor_parameters = c("Parameter", "Coefficient", "SE", "Exp_Coefficient", "t",
    "df_error", "p"),
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  t_with_df = TRUE,
  exponentiate = FALSE,
  ci = getOption("apa7.ci", 0.95),
  ...,
  labels = NULL
)

# S3 method for class 'merMod'
apa_parameters(
  fit,
  predictor_parameters = c("Parameter", "Coefficient", "SE", "Exp_Coefficient", "t", "z",
    "df_error", "p"),
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  t_with_df = TRUE,
  exponentiate = NULL,
  random = TRUE,
  effect_headings = TRUE,
  random_scale = c("sd", "variance"),
  equivalence = NULL,
  ...,
  labels = NULL
)

# S3 method for class 'glmmTMB'
apa_parameters(
  fit,
  predictor_parameters = c("Parameter", "Coefficient", "SE", "Exp_Coefficient", "t", "z",
    "df_error", "p"),
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  t_with_df = TRUE,
  exponentiate = NULL,
  random = TRUE,
  effect_headings = TRUE,
  random_scale = c("sd", "variance"),
  ...,
  labels = NULL
)

# S3 method for class 'lme'
apa_parameters(
  fit,
  predictor_parameters = c("Parameter", "Coefficient", "SE", "t", "df_error", "p"),
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  t_with_df = TRUE,
  random = TRUE,
  effect_headings = TRUE,
  random_scale = c("sd", "variance"),
  ...,
  labels = NULL
)

# S3 method for class 'mlm'
apa_parameters(
  fit,
  predictor_parameters = c("Parameter", "Coefficient", "SE", "Std_Coefficient", "t",
    "df_error", "p"),
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  t_with_df = TRUE,
  outcomes = c("rows", "columns"),
  ...,
  labels = NULL
)

# S3 method for class 'multinom'
apa_parameters(
  fit,
  predictor_parameters = c("Parameter", "Coefficient", "SE", "Exp_Coefficient", "z", "p"),
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  t_with_df = TRUE,
  exponentiate = TRUE,
  category_headings = TRUE,
  ...,
  labels = NULL
)

# S3 method for class 'polr'
apa_parameters(
  fit,
  predictor_parameters = c("Parameter", "Coefficient", "SE", "Exp_Coefficient", "z", "p"),
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  t_with_df = TRUE,
  exponentiate = NULL,
  thresholds = TRUE,
  ...,
  labels = NULL
)

# S3 method for class 'clm'
apa_parameters(
  fit,
  predictor_parameters = c("Parameter", "Coefficient", "SE", "Exp_Coefficient", "z", "p"),
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  t_with_df = TRUE,
  exponentiate = NULL,
  thresholds = TRUE,
  ...,
  labels = NULL
)

# S3 method for class 'lm'
apa_parameters(
  fit,
  predictor_parameters = c("Parameter", "Coefficient", "SE", "Std_Coefficient", "t",
    "df_error", "p"),
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  t_with_df = TRUE,
  equivalence = NULL,
  ...,
  labels = NULL
)

# S3 method for class 'list'
apa_parameters(
  fit,
  predictor_parameters = NULL,
  starred = "deltaR2",
  bolded = NA,
  column_formats = NULL,
  t_with_df = TRUE,
  performance_parameters = c("R2", "deltaR2"),
  performance_layout = c("rows", "columns"),
  models = c("rows", "columns"),
  ...,
  predictor_headings = NULL,
  labels = NULL
)

# S3 method for class 'plm'
apa_parameters(
  fit,
  predictor_parameters = c("Parameter", "Coefficient", "SE", "t", "z", "df_error", "p"),
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  t_with_df = TRUE,
  ci = getOption("apa7.ci", 0.95),
  vcov = NULL,
  vcov_args = NULL,
  ...,
  labels = NULL
)

# S3 method for class 'zeroinfl'
apa_parameters(
  fit,
  predictor_parameters = c("Parameter", "Coefficient", "SE", "Exp_Coefficient", "z", "p"),
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  t_with_df = TRUE,
  exponentiate = TRUE,
  component_headings = TRUE,
  ...,
  labels = NULL
)

# S3 method for class 'hurdle'
apa_parameters(
  fit,
  predictor_parameters = c("Parameter", "Coefficient", "SE", "Exp_Coefficient", "z", "p"),
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  t_with_df = TRUE,
  exponentiate = TRUE,
  component_headings = TRUE,
  ...,
  labels = NULL
)

# S3 method for class 'rq'
apa_parameters(
  fit,
  predictor_parameters = c("Parameter", "Coefficient", "SE", "t", "df_error", "p"),
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  t_with_df = TRUE,
  se = c("nid", "iid", "ker", "boot"),
  ci = getOption("apa7.ci", 0.95),
  ...,
  labels = NULL
)

# S3 method for class 'rqs'
apa_parameters(
  fit,
  predictor_parameters = c("Parameter", "Coefficient", "SE", "t", "df_error", "p"),
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  t_with_df = TRUE,
  se = c("nid", "iid", "ker", "boot"),
  ci = getOption("apa7.ci", 0.95),
  quantiles = c("columns", "rows"),
  ...,
  labels = NULL
)

# S3 method for class 'rlmerMod'
apa_parameters(
  fit,
  predictor_parameters = c("Parameter", "Coefficient", "SE", "t", "z", "df_error", "p"),
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  t_with_df = TRUE,
  random = TRUE,
  effect_headings = TRUE,
  random_scale = c("sd", "variance"),
  ...,
  labels = NULL
)

# S3 method for class 'ols'
apa_parameters(fit, ..., labels = NULL)

# S3 method for class 'lrm'
apa_parameters(fit, ..., labels = NULL)

# S3 method for class 'orm'
apa_parameters(fit, ..., labels = NULL)

# S3 method for class 'rlm'
apa_parameters(
  fit,
  predictor_parameters = c("Parameter", "Coefficient", "SE", "t", "df_error", "p"),
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  t_with_df = TRUE,
  ...,
  labels = NULL
)

# S3 method for class 'lmrob'
apa_parameters(
  fit,
  predictor_parameters = c("Parameter", "Coefficient", "SE", "t", "df_error", "p"),
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  t_with_df = TRUE,
  ...,
  labels = NULL
)

# S3 method for class 'glmrob'
apa_parameters(
  fit,
  predictor_parameters = c("Parameter", "Coefficient", "SE", "Exp_Coefficient", "z", "p"),
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  t_with_df = TRUE,
  exponentiate = NULL,
  ...,
  labels = NULL
)

# S3 method for class 'svyglm'
apa_parameters(
  fit,
  predictor_parameters = c("Parameter", "Coefficient", "SE", "Exp_Coefficient", "t",
    "df_error", "p"),
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  t_with_df = TRUE,
  exponentiate = NULL,
  ...,
  labels = NULL
)

# S3 method for class 'svyolr'
apa_parameters(
  fit,
  predictor_parameters = c("Parameter", "Coefficient", "SE", "Exp_Coefficient", "t",
    "df_error", "p"),
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  t_with_df = TRUE,
  exponentiate = NULL,
  thresholds = TRUE,
  ci = getOption("apa7.ci", 0.95),
  ...,
  labels = NULL
)

# S3 method for class 'svycoxph'
apa_parameters(
  fit,
  predictor_parameters = c("Parameter", "Coefficient", "SE", "Exp_Coefficient", "z", "p"),
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  t_with_df = TRUE,
  exponentiate = TRUE,
  ...,
  labels = NULL
)

# S3 method for class 'coxph'
apa_parameters(
  fit,
  predictor_parameters = c("Parameter", "Coefficient", "SE", "Exp_Coefficient", "z", "p"),
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  t_with_df = TRUE,
  exponentiate = TRUE,
  ...,
  labels = NULL
)

# S3 method for class 'clogit'
apa_parameters(
  fit,
  predictor_parameters = c("Parameter", "Coefficient", "SE", "Exp_Coefficient", "z", "p"),
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  t_with_df = TRUE,
  exponentiate = TRUE,
  ...,
  labels = NULL
)

# S3 method for class 'coxph.penal'
apa_parameters(
  fit,
  predictor_parameters = c("Parameter", "Coefficient", "SE", "Exp_Coefficient", "z", "p"),
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  t_with_df = TRUE,
  exponentiate = TRUE,
  ci = getOption("apa7.ci", 0.95),
  ...,
  labels = NULL
)

# S3 method for class 'survreg'
apa_parameters(
  fit,
  predictor_parameters = c("Parameter", "Coefficient", "SE", "Exp_Coefficient", "z", "p"),
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  t_with_df = TRUE,
  exponentiate = NULL,
  ...,
  labels = NULL
)

# S3 method for class 'psm'
apa_parameters(
  fit,
  predictor_parameters = c("Parameter", "Coefficient", "SE", "Exp_Coefficient", "z", "p"),
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  t_with_df = TRUE,
  exponentiate = NULL,
  ...,
  labels = NULL
)

# S3 method for class 'tobit'
apa_parameters(
  fit,
  predictor_parameters = c("Parameter", "Coefficient", "SE", "z", "p"),
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  t_with_df = TRUE,
  ...,
  labels = NULL
)

# S3 method for class 'censReg'
apa_parameters(
  fit,
  predictor_parameters = c("Parameter", "Coefficient", "SE", "z", "p"),
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  t_with_df = TRUE,
  ...,
  labels = NULL
)

# S3 method for class 'vglm'
apa_parameters(
  fit,
  predictor_parameters = c("Parameter", "Coefficient", "SE", "z", "p"),
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  t_with_df = TRUE,
  ...,
  labels = NULL
)

# S3 method for class 'glm_weightit'
apa_parameters(
  fit,
  predictor_parameters = c("Parameter", "Coefficient", "SE", "Exp_Coefficient", "z", "p"),
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  t_with_df = TRUE,
  exponentiate = NULL,
  covariates = TRUE,
  ci = getOption("apa7.ci", 0.95),
  ...,
  labels = NULL
)

# S3 method for class 'ordinal_weightit'
apa_parameters(
  fit,
  predictor_parameters = c("Parameter", "Coefficient", "SE", "Exp_Coefficient", "z", "p"),
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  t_with_df = TRUE,
  exponentiate = NULL,
  thresholds = TRUE,
  covariates = TRUE,
  ci = getOption("apa7.ci", 0.95),
  ...,
  labels = NULL
)

# S3 method for class 'multinom_weightit'
apa_parameters(
  fit,
  predictor_parameters = c("Parameter", "Coefficient", "SE", "Exp_Coefficient", "z", "p"),
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  t_with_df = TRUE,
  exponentiate = TRUE,
  category_headings = TRUE,
  covariates = TRUE,
  ci = getOption("apa7.ci", 0.95),
  ...,
  labels = NULL
)

# S3 method for class 'coxph_weightit'
apa_parameters(
  fit,
  predictor_parameters = c("Parameter", "Coefficient", "SE", "Exp_Coefficient", "z", "p"),
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  t_with_df = TRUE,
  exponentiate = TRUE,
  covariates = TRUE,
  ci = getOption("apa7.ci", 0.95),
  ...,
  labels = NULL
)
```

## Arguments

- fit:

  a fitted model: `lm`, `glm` (including
  [`MASS::glm.nb`](https://rdrr.io/pkg/MASS/man/glm.nb.html)), `aov`,
  `aovlist`, afex (`afex_aov`, `mixed`), ordinal
  ([`MASS::polr`](https://rdrr.io/pkg/MASS/man/polr.html),
  [`ordinal::clm`](https://rdrr.io/pkg/ordinal/man/clm.html)), mixed
  ([`lme4::lmer`](https://rdrr.io/pkg/lme4/man/lmer.html),
  [`lme4::glmer`](https://rdrr.io/pkg/lme4/man/glmer.html),
  [`glmmTMB::glmmTMB`](https://rdrr.io/pkg/glmmTMB/man/glmmTMB.html),
  [`nlme::lme`](https://rdrr.io/pkg/nlme/man/lme.html)), generalized
  least squares ([`nlme::gls`](https://rdrr.io/pkg/nlme/man/gls.html)),
  generalized additive
  ([`mgcv::gam`](https://rdrr.io/pkg/mgcv/man/gam.html),
  [`mgcv::bam`](https://rdrr.io/pkg/mgcv/man/bam.html)), structural
  equation (`lavaan`), meta-analysis
  ([`metafor::rma`](https://wviechtb.github.io/metafor/reference/rma.uni.html)),
  multinomial
  ([`nnet::multinom`](https://rdrr.io/pkg/nnet/man/multinom.html)),
  zero-inflated and hurdle
  ([`pscl::zeroinfl`](https://rdrr.io/pkg/pscl/man/zeroinfl.html),
  [`pscl::hurdle`](https://rdrr.io/pkg/pscl/man/hurdle.html)), beta
  ([`betareg::betareg`](https://rdrr.io/pkg/betareg/man/betareg.html)),
  quantile ([`quantreg::rq`](https://rdrr.io/pkg/quantreg/man/rq.html)),
  robust ([`MASS::rlm`](https://rdrr.io/pkg/MASS/man/rlm.html),
  [`robustbase::lmrob`](https://rdrr.io/pkg/robustbase/man/lmrob.html),
  [`robustbase::glmrob`](https://rdrr.io/pkg/robustbase/man/glmrob.html)),
  linear with robust standard errors
  ([`estimatr::lm_robust`](https://declaredesign.org/r/estimatr/reference/lm_robust.html)),
  survival
  ([`survival::coxph`](https://rdrr.io/pkg/survival/man/coxph.html),
  including penalized Cox models with frailties,
  [`survival::survreg`](https://rdrr.io/pkg/survival/man/survreg.html),
  [`rms::psm`](https://rdrr.io/pkg/rms/man/psm.html)), mixed-effects Cox
  ([`coxme::coxme`](https://rdrr.io/pkg/coxme/man/coxme.html)),
  conditional logistic
  ([`survival::clogit`](https://rdrr.io/pkg/survival/man/clogit.html)),
  rms ([`rms::ols`](https://rdrr.io/pkg/rms/man/ols.html),
  [`rms::lrm`](https://rdrr.io/pkg/rms/man/lrm.html),
  [`rms::orm`](https://rdrr.io/pkg/rms/man/orm.html), refit as `lm`,
  `glm`, or [`ordinal::clm`](https://rdrr.io/pkg/ordinal/man/clm.html)
  models), Tobit
  ([`AER::tobit`](https://rdrr.io/pkg/AER/man/tobit.html),
  [`censReg::censReg`](https://rdrr.io/pkg/censReg/man/censReg.html),
  [`VGAM::vglm`](https://rdrr.io/pkg/VGAM/man/vglm.html) with the
  [`VGAM::tobit`](https://rdrr.io/pkg/VGAM/man/tobit.html) family),
  ordinal mixed
  ([`ordinal::clmm`](https://rdrr.io/pkg/ordinal/man/clmm.html)),
  generalized estimating equations
  ([`geepack::geeglm`](https://rdrr.io/pkg/geepack/man/geeglm.html),
  [`gee::gee`](https://rdrr.io/pkg/gee/man/gee.html)), survey-weighted
  ([`survey::svyglm`](https://rdrr.io/pkg/survey/man/svyglm.html),
  [`survey::svyolr`](https://rdrr.io/pkg/survey/man/svyolr.html),
  [`survey::svycoxph`](https://rdrr.io/pkg/survey/man/svycoxph.html)),
  instrumental-variable
  ([`ivreg::ivreg`](https://zeileis.github.io/ivreg/reference/ivreg.html)),
  fixed-effects
  ([`fixest::feols`](https://lrberge.github.io/fixest/reference/feols.html),
  [`fixest::feglm`](https://lrberge.github.io/fixest/reference/feglm.html),
  and several estimations at once, `fixest_multi`), panel
  ([`plm::plm`](https://rdrr.io/pkg/plm/man/plm.html)), weighted for
  covariate balance (WeightIt, e.g.,
  [`WeightIt::glm_weightit`](https://ngreifer.github.io/WeightIt/reference/glm_weightit.html)),
  Firth logistic
  ([`logistf::logistf`](https://rdrr.io/pkg/logistf/man/logistf.html)),
  robust linear mixed
  ([`robustlmm::rlmer`](https://rdrr.io/pkg/robustlmm/man/rlmer.html)),
  pooled after multiple imputation (`mice`: `mira` and `mipo` objects of
  `lm`, `glm`, [`lme4::lmer`](https://rdrr.io/pkg/lme4/man/lmer.html),
  and [`lme4::glmer`](https://rdrr.io/pkg/lme4/man/glmer.html)
  analyses), or multivariate linear (`lm(cbind(y1, y2) ~ x)`) models, or
  a named list of models of the same kind (see
  `performance_parameters`), or a named list of such lists (see
  **Several models of each outcome**)

- predictor_parameters:

  columns to display, in order, named as in
  [`parameters::model_parameters()`](https://easystats.github.io/parameters/reference/model_parameters.html):
  `"Parameter"`, `"Coefficient"`, `"SE"`, `"Coefficient_SE"` (the
  coefficient and its standard error in one cell, e.g., 0.06 (0.01)),
  `"Coefficient_CI"` (the coefficient and its confidence interval in one
  cell, e.g., 0.82 \[0.57, 1.07\]), `"Std_Coefficient_CI"` (the
  confidence interval of the standardized coefficient, for models that
  have `"Std_Coefficient"`: the interval of the coefficient, rescaled in
  the same way, with the standard deviations taken as known),
  `"Std_Coefficient"` (standardized coefficient, \\\beta\\), `"CI"`,
  `"t"`, `"z"`, `"Chi2"` (Firth logistic regressions), `"df_error"`,
  `"p"`, and, for models with a log or logit link, `"Exp_Coefficient"`
  and `"Exp_CI"`. If named vector, column names will be vector names.
  Columns not present in the model output (e.g., `t` for a model tested
  with *z*) are silently dropped. For lists of models, `NULL` (default)
  uses the default for each model's class. Add `"CI"` to show confidence
  intervals as \[*LL*, *UL*\] (headed, e.g., "95% CI"), and, for `glm`,
  `polr`, and `clm` models, `"Exp_CI"` to show confidence intervals of
  exponentiated coefficients (headed, e.g., "95% CI for *OR*").
  Confidence intervals are not shown by default, except for Firth
  logistic regressions (`logistf`).

- starred:

  columns to which significance stars are added (e.g., `"Coefficient"`
  or `"p"`). `NULL` or `NA` for none.

- bolded:

  columns whose values are bolded when *p* \\\le\\ .05 (e.g.,
  `"Coefficient"`). `NULL` or `NA` (default) for none.

- column_formats:

  [`column_formats()`](https://wjschne.github.io/apa7/reference/column_formats.md)
  object to format columns. If `NULL` (default), the column formats set
  with
  [`apa7_defaults()`](https://wjschne.github.io/apa7/reference/apa7_defaults.md).

- t_with_df:

  if `TRUE` (default), the *t* column header includes the degrees of
  freedom (e.g., *t*(29)), and the *df* column is dropped, when all rows
  have the same *df*. If `FALSE`, *t* and *df* are separate columns, as
  they always are for lists of models.

- ...:

  arguments passed to methods. For `lm`, `glm`, `polr`, `clm`,
  `stanreg`, and `brmsfit` models, further arguments are passed to
  [`parameters::model_parameters()`](https://easystats.github.io/parameters/reference/model_parameters.html).
  For example, `vcov = "HC3"` gives heteroskedasticity-consistent
  (robust) standard errors, and the test statistics, *p*-values, and
  confidence intervals are based on them. In lists of most models, so
  are the tests of the change in fit (see Details). `vcov = ~school`
  gives standard errors clustered by school (see Details). `ci = .90`
  sets the confidence level.

- labels:

  named character vector of variable labels, named by the variables
  (e.g., `c(ses = "Socioeconomic status")`). Each variable is named by
  its label, as written, in the terms (e.g., `ses [High]` becomes
  "Socioeconomic status–High", and an interaction with `grade` becomes
  "Socioeconomic status × Grade"), headings, and note. Factor levels are
  not labeled. They are added to the default labels set with
  [`apa7_defaults()`](https://wjschne.github.io/apa7/reference/apa7_defaults.md)
  (`labels`, or the `labels` of `column_formats`), and replace them for
  the variables they name.

- exponentiate:

  if `NULL` (default), exponentiated coefficients are added when the
  model's link function is logit or log (i.e., odds ratios, risk ratios,
  or incidence rate ratios); for beta regression models, only for a
  logit link of the mean; for parametric survival models
  ([`survival::survreg`](https://rdrr.io/pkg/survival/man/survreg.html),
  [`rms::psm`](https://rdrr.io/pkg/rms/man/psm.html)), when the
  distribution models log time (time ratios). Cox models
  ([`survival::coxph`](https://rdrr.io/pkg/survival/man/coxph.html))
  default to `TRUE` (hazard ratios), as do conditional logistic
  regressions
  ([`survival::clogit`](https://rdrr.io/pkg/survival/man/clogit.html),
  odds ratios), Firth logistic regressions (`logistf`), and the
  multinomial and Cox models of WeightIt. Pooled estimates from
  [`mice::pool()`](https://amices.org/mice/reference/pool.html) (`mipo`)
  default to `FALSE`, because the link function of their analyses is not
  stored. If `TRUE`, exponentiated coefficients are always added. If
  `FALSE`, they are never added.

- equivalence:

  equivalence bounds of coefficients, named by the predictors: a single
  number *x* for \\-x\\ and \\x\\, or two numbers for the lower and
  upper bounds (e.g., `list(age = .5, group = c(-1, 3))`). When the
  table shows exponentiated coefficients (e.g., odds ratios), the bounds
  are ratios. `NULL` (default) means no equivalence tests. Not for lists
  of models. See **Equivalence tests**.

- random:

  for mixed models, if `TRUE` (default), random-effect standard
  deviations and correlations (and the residual standard deviation, for
  linear mixed models) are displayed below the fixed effects.

- effect_headings:

  for mixed models, if `TRUE` (default), the fixed and random effects
  are introduced by heading rows ("Fixed effects" and "Random effects"),
  with the effects indented below them. Headings are added only when
  random effects are displayed. The random-effects heading names the
  statistic of the *SD* (or variance) rows (e.g., "Random effects
  (*SD*)"), and each cluster (grouping factor) gets a subheading with
  its terms indented below it; correlation (or covariance) rows name
  their own statistic (e.g., "*r* (Constant, Days)"). Without headings,
  each random-effect label names its cluster and statistic (e.g.,
  "Subject: *SD* (Days)").

- random_scale:

  for mixed models, `"sd"` (default) displays random effects as standard
  deviations (*SD*) and correlations (*r*), and `"variance"` displays
  them as variances (*Var*) and covariances (*Cov*).

- component_headings:

  for models with two components, if `TRUE` (default), each component is
  introduced by a heading row, with its coefficients indented below it.
  If `FALSE`, there are no heading rows, and the second component's
  coefficients are labeled instead: "Precision: " for the precision
  model of beta regression models
  ([`betareg::betareg`](https://rdrr.io/pkg/betareg/man/betareg.html)),
  and "Zero-inflation: " or "Zero hurdle: " for the zero model of
  zero-inflated and hurdle models
  ([`pscl::zeroinfl`](https://rdrr.io/pkg/pscl/man/zeroinfl.html),
  [`pscl::hurdle`](https://rdrr.io/pkg/pscl/man/hurdle.html)).

- thresholds:

  for ordinal models, if `TRUE` (default), threshold (cutpoint) rows are
  displayed below the predictors. For `lavaan` models, if `TRUE`, a
  section for the thresholds of ordinal indicators is added (`FALSE` by
  default).

- ci:

  for quantile regression
  ([`quantreg::rq`](https://rdrr.io/pkg/quantreg/man/rq.html)),
  `lavaan`, generalized estimating equation
  ([`geepack::geeglm`](https://rdrr.io/pkg/geepack/man/geeglm.html)),
  robust linear
  ([`estimatr::lm_robust`](https://declaredesign.org/r/estimatr/reference/lm_robust.html)),
  panel ([`plm::plm`](https://rdrr.io/pkg/plm/man/plm.html)),
  [`gee::gee`](https://rdrr.io/pkg/gee/man/gee.html), survey-weighted
  ordinal
  ([`survey::svyolr`](https://rdrr.io/pkg/survey/man/svyolr.html)),
  WeightIt, and pooled (`mice`: `mira` and `mipo`) models, the
  confidence level of the intervals shown when `predictor_parameters`
  includes `"CI"` (default: .95, or the level set with
  `apa7_defaults(ci = )`). For `mediation` objects, the level is set by
  `conf.level` in
  [`mediation::mediate()`](https://rdrr.io/pkg/mediation/man/mediate.html),
  and for Firth logistic regressions, by `alpha` in
  [`logistf::logistf()`](https://rdrr.io/pkg/logistf/man/logistf.html).
  For other models, pass `ci` in `...` to
  [`parameters::model_parameters()`](https://easystats.github.io/parameters/reference/model_parameters.html).

- stage:

  for instrumental-variable models (`ivreg`, and `fixest` models with
  instruments), which regressions to show: `"second"` (default), the
  model's estimates, or `"first"`, the first-stage regression of each
  instrumented predictor on the instruments and the other predictors.

- terms:

  for generalized additive models
  ([`mgcv::gam`](https://rdrr.io/pkg/mgcv/man/gam.html)), which terms to
  show: `"all"` (default) for the parametric terms and the smooth terms
  under their own headings, `"parametric"`, or `"smooth"`

- correlation_rows:

  for generalized estimating equations
  ([`geepack::geeglm`](https://rdrr.io/pkg/geepack/man/geeglm.html)),
  whether the estimated parameters of the working correlation are shown
  below the coefficients. If `NULL` (default), they are shown when there
  is a single parameter (\\\alpha\\ of exchangeable and AR(1)
  structures), and not for unstructured correlations, which have one for
  each pair of occasions.

- se:

  for quantile regression models, the method of computing standard
  errors, passed to
  [`quantreg::summary.rq()`](https://rdrr.io/pkg/quantreg/man/summary.rq.html):
  `"nid"` (default) for Hendricks-Koenker sandwich estimates, which
  allow the errors to differ across cases, `"iid"` for estimates that
  assume independent and identically distributed errors, `"ker"` for
  Powell kernel estimates, or `"boot"` for bootstrap estimates.
  (quantreg's own default for fewer than 1,000 cases, `"rank"`, gives
  confidence intervals without standard errors.) For generalized
  estimating equations fit with
  [`gee::gee()`](https://rdrr.io/pkg/gee/man/gee.html), `"robust"`
  (default) for the sandwich estimates or `"naive"` for the model-based
  estimates. In lists of models, the Wald tests of the change in fit use
  the same kind of standard errors.

- standardize:

  for `lavaan` models, if `TRUE` (default), fully standardized estimates
  (\\\beta\\) are displayed with their standard errors and *p*-values.
  If `FALSE`, unstandardized estimates (*B*) are displayed.

- variances, intercepts:

  for `lavaan` models, if `TRUE`, sections for (residual) variances or
  intercepts are added. Both are `FALSE` by default. (The `variance`
  argument of
  [`apa_loadings()`](https://wjschne.github.io/apa7/reference/apa_loadings.md)
  is different: it adds rows for the variance explained by each factor.)

- groups:

  for multiple-group `lavaan` models, `"columns"` (default) shows the
  groups side by side, each under a column spanner, and `"rows"` stacks
  them, each under a heading row. For path models,
  `outcomes = "columns"` shows only the regressions, with a row for each
  predictor and a column spanner for each outcome.

- outcomes:

  for multivariate linear models (`lm(cbind(y1, y2) ~ x)`), where each
  outcome's coefficients go: `"rows"` (default), under a heading row for
  each outcome, or `"columns"`, side by side under a column spanner for
  each outcome.

- component:

  for `lavaan` models, the kinds of parameters to show, as in
  [`parameters::model_parameters()`](https://easystats.github.io/parameters/reference/model_parameters.html):
  any of `"loading"`, `"regression"`, `"correlation"`, `"defined"`
  (e.g., indirect effects), `"variance"`, and `"mean"` (intercepts), or
  `"all"` (with thresholds, too). `NULL` (default) shows the first four,
  and the sections added with `variances`, `intercepts`, and
  `thresholds`. One kind alone has no heading row.

- conditions:

  for
  [`mediation::mediate()`](https://rdrr.io/pkg/mediation/man/mediate.html)
  objects whose effects differ between the treatment and control
  conditions, `"average"` (default) for effects averaged over the
  conditions, or `"separate"` for the effects in each condition. Effects
  that do not differ are shown once either way.

- studies:

  for meta-analyses
  ([`metafor::rma()`](https://wviechtb.github.io/metafor/reference/rma.uni.html)),
  if `TRUE`, the table has a row for each study (its effect size,
  confidence interval, and weight) followed by the pooled estimate. If
  `FALSE`, the table has the model's coefficients (the pooled estimate,
  or the intercept and moderators of a meta-regression). If `NULL`
  (default), `TRUE` for models without moderators and `FALSE` for
  meta-regressions.

- weights:

  for the study rows of meta-analyses, if `TRUE` (default), each study's
  percentage of the total weight is shown

- transform:

  for meta-analyses, if `TRUE` (default), effect sizes computed on a
  transformed scale are shown on their original scale: log risk ratios,
  odds ratios, incidence rate ratios, and ratios of means are
  exponentiated, and Fisher's *z*-transformed correlations are converted
  back to correlations. In meta-regressions, exponentiated coefficients
  are added in a separate column. If `FALSE`, estimates stay on the
  scale on which they were analyzed.

- ci_method:

  for [`lme4::lmer`](https://rdrr.io/pkg/lme4/man/lmer.html) models
  pooled after multiple imputation (`mira`), how the standard errors and
  degrees of freedom of each data set are computed: `"kenward"`
  (Kenward-Roger, the default when `NULL`), `"satterthwaite"`, or
  `"mice"` (those of
  [`mice::pool()`](https://amices.org/mice/reference/pool.html)). Other
  pooled models do not use it. For the `ci_method` of mixed models that
  are not pooled, see Details.

- category_headings:

  for multinomial models, if `TRUE` (default), the coefficients of each
  outcome category are introduced by a heading row that names the
  comparison (e.g., "Part time vs. Not working"), with the predictors
  indented below it. If `FALSE`, each row is labeled with its category
  and predictor (e.g., "Part time: Children").

- performance_parameters:

  for lists of models, model comparison metrics passed to
  [`apa_performance_comparison()`](https://wjschne.github.io/apa7/reference/apa_performance_comparison.md).
  If `NULL`, no metrics are added. By default, they depend on the kind
  of model and the layout (see Details): in rows
  (`performance_layout = "rows"`), each model's fit, its change, the
  test of the change (with its degrees of freedom in the label and its
  stars), and an information criterion; in columns, `R2` and `deltaR2`
  (and, for mixed models, `R2_conditional` and `deltaR2_conditional`,
  with `R2` the marginal *R*^2^), except for models without a valid
  *R*^2^ or nested tests: `R2`, `deltaR2`, and `AIC` for GAMs, `R1` and
  `AIC` for quantile regressions, `Pillai` for multivariate regressions,
  `Sigma_robust` for `rlm`, `QIC` for generalized estimating equations,
  `AIC` for `gls`, `zeroinfl`, and `hurdle` models, `R2`, `ELPD`, and
  `LOOIC` for Bayesian models, `Concordance` for survey-weighted Cox
  models, and, for instrumental-variable and `fixest` models, the
  residual *SD* (IV models) or *R*^2^ and the within *R*^2^ (linear
  `fixest` models) or McFadden's pseudo-*R*^2^ and *AIC* (`fixest`
  GLMs), and, for panel regressions (`plm`), *R*^2^ (and the within
  *R*^2^ for within models).

- performance_layout:

  for lists of models, where the model comparison metrics go: `"rows"`
  (default) adds a row for each metric below the model's parameters (and
  random effects), labeled in the variable column (e.g., *R*^2^ and
  \\\Delta R^2\\) with its value in the first value column, as in many
  hierarchical regression tables, and metrics without a value (e.g., the
  change in *R*^2^ of the first model) are left out; `"columns"` (the
  default before apa7 0.3.0) adds a column for each metric, with its
  value on the model's heading row.

- models:

  for lists of models, where each model goes: `"rows"` (default), under
  a heading row, or `"columns"`, side by side under a column spanner,
  e.g., for the same predictors of several outcomes. Side by side, each
  parameter has one row for all the models (beside a mixed model, the
  predictors of other models are among its fixed effects), the fit
  statistics are in rows below, and the degrees of freedom of the tests
  of change have a row of their own if they differ. To leave room for
  several models, standardized coefficients, *t* or *z*, and their
  degrees of freedom are left out unless `predictor_parameters` includes
  them. For an even narrower table, use
  `predictor_parameters = "Coefficient_SE"` with
  `starred = "Coefficient"`.

- predictor_headings:

  named list that puts predictors under headings, e.g.,
  `list(Controls = c("age", "sex"), "Level 2" = "team_size")`. `NULL`
  (default) for no headings. See **Predictors under headings**.

- vcov:

  for panel models ([`plm::plm`](https://rdrr.io/pkg/plm/man/plm.html)),
  the covariance matrix of the coefficients behind the standard errors,
  tests, and intervals of the table and of the tests of lists of models:
  `NULL` (default), plm's ordinary estimate; a character string, `"HC0"`
  to `"HC4"` (cluster-robust estimates of that type, from
  [`plm::vcovHC()`](https://zeileis.codeberg.page/sandwich/reference/vcovHC.html)),
  `"vcovHC"`, `"vcovBK"`, `"vcovSCC"`, `"vcovNW"`, or `"vcovDC"` (the
  plm function of that name); a function that takes the model (e.g.,
  [`plm::vcovHC`](https://zeileis.codeberg.page/sandwich/reference/vcovHC.html));
  or a matrix. For other models, `vcov` is passed to
  [`parameters::model_parameters()`](https://easystats.github.io/parameters/reference/model_parameters.html)
  through `...`.

- vcov_args:

  for panel models ([`plm::plm`](https://rdrr.io/pkg/plm/man/plm.html)),
  a list of arguments passed to the function that `vcov` names (e.g.,
  `list(cluster = "time")`). Default: `NULL` (none).

- quantiles:

  for quantile regression models with several quantiles
  (`quantreg::rq(tau = c(.25, .5, .75))`), `"columns"` (default) to show
  each quantile's estimates side by side under a column spanner (e.g.,
  "\\\tau\\ = .25"), or `"rows"` to stack them under heading rows

- covariates:

  for models fit with WeightIt, if `TRUE` (default), all coefficients
  are shown. If `FALSE`, only the constant (or thresholds) and the terms
  with the treatment, including its interactions, are shown.

## Value

`apa7_tbl` (tibble)

## Details

For lists of models in rows (the default layout), each model's
statistics follow its parameters, and the first model is tested against
a model with only a constant (and the random effects of mixed models).
The test row is starred, and the note defines it. The defaults by kind
of model are:

|  |  |  |  |
|----|----|----|----|
| Models | Fit | Test of the change | Also |
| `lm`; `glm` with an estimated dispersion | *R*^2^ and \\\Delta R^2\\ | *F* |  |
| `glm` with a fixed dispersion (e.g., binomial, Poisson) | pseudo-*R*^2^ | likelihood ratio \\\chi^2\\ | *AIC* |
| `polr`, `clm`, `multinom`, `betareg` | pseudo-*R*^2^ | likelihood ratio \\\chi^2\\ | *AIC* |
| `zeroinfl`, `hurdle` |  | likelihood ratio \\\chi^2\\ | *AIC* |
| Mixed models (`lme4`, `glmmTMB`, `nlme`, `clmm`) | marginal and conditional *R*^2^ | likelihood ratio \\\chi^2\\ | *AIC* |
| `coxph`, `clogit`, `survreg`, `psm` | Nagelkerke's *R*^2^ and *C* | likelihood ratio \\\chi^2\\ (Cox models: the first model against a model with no predictors) | *AIC* |
| Meta-analyses ([`metafor::rma`](https://wviechtb.github.io/metafor/reference/rma.uni.html) and `rma.mv`) | \\R^2\\, the proportion of heterogeneity explained by the moderators (not for `rma.mv`) | likelihood ratio \\\chi^2\\ (models with different moderators are refit by maximum likelihood) | *AIC* |
| Robust mixed models (`rlmer`) | marginal and conditional *R*^2^ | robust Wald *F* of the added fixed effects |  |
| Mixed-effects Cox models (`coxme`) |  | likelihood ratio \\\chi^2\\ of the integrated partial likelihoods (the first model against a model with only the random effects) | *AIC* |
| `tobit` | Nagelkerke's *R*^2^ | likelihood ratio \\\chi^2\\ | *AIC* |
| `lmrob` | robust *R*^2^ and its change | robust Wald \\\chi^2\\ |  |
| `glmrob` |  | robust Wald \\\chi^2\\ |  |
| WeightIt models (e.g., `lm_weightit`) |  | Wald \\\chi^2\\ of the added terms, for models with the same weights |  |
| Firth logistic regressions (`logistf`) | Tjur's *R*^2^ | penalized likelihood ratio \\\chi^2\\ |  |
| `lm_robust` | *R*^2^ and \\\Delta R^2\\ | robust Wald *F* of the added coefficients |  |
| `rlm` | robust residual scale | none |  |
| `rq` | *R*^1^ | Wald *F* of the added coefficients ([`quantreg::anova.rq()`](https://rdrr.io/pkg/quantreg/man/anova.rq.html)) | *AIC* |
| GEE (`geeglm`, `gee`) | QIC | Wald \\\chi^2\\ of the added terms |  |
| Survey-weighted Gaussian GLMs (`svyglm`) | *R*^2^ and \\\Delta R^2\\ | design-based Wald *F* of the added terms |  |
| Other survey-weighted GLMs (e.g., binomial, Poisson) | Nagelkerke's pseudo-*R*^2^ | design-based Wald *F* of the added terms |  |
| Survey-weighted ordinal models (`svyolr`) | McFadden's pseudo-*R*^2^ | design-based Wald *F* of the added terms |  |
| Survey-weighted Cox models (`svycoxph`) | *C* | design-based Wald *F* of the added terms |  |
| Pooled models after multiple imputation (`mira`) | pooled *R*^2^ and \\\Delta R^2\\ (`lm` analyses only) | pooled Wald *F* of the added terms ([`mice::D1()`](https://amices.org/mice/reference/D1.html); for one coefficient, the square of its pooled *t* test) |  |
| Pooled mixed models (`mira` of `lmer` and `glmer`) | marginal and conditional *R*^2^, averaged | pooled Wald *F* of the added fixed effects |  |
| Instrumental-variable models (`ivreg`, and `fixest` models with instruments) | residual *SD* | Wald *F* of the added coefficients |  |
| Linear fixed-effects models ([`fixest::feols`](https://lrberge.github.io/fixest/reference/feols.html)) | *R*^2^ and the within *R*^2^ | Wald *F* of the added coefficients (the first model against a model with only the fixed effects) |  |
| Panel regressions (`plm`) | *R*^2^, and the within *R*^2^ for fixed-effects (within) models | Wald *F* of the added coefficients, from the covariance matrix of `vcov` (the first model against a model with only the fixed effects for within models) |  |
| Fixed-effects GLMs ([`fixest::feglm`](https://lrberge.github.io/fixest/reference/feglm.html), [`fixest::fepois`](https://lrberge.github.io/fixest/reference/feglm.html)) | McFadden's pseudo-*R*^2^ | Wald *F* of the added coefficients | *AIC* |
| Multivariate regressions (`mlm`) |  | approximate *F* of Pillai's trace for the added terms ([`stats::anova.mlm()`](https://rdrr.io/r/stats/anova.mlm.html)) |  |
| GAMs (`mgcv`) | *R*^2^ and \\\Delta R^2\\ | none | *AIC* |
| Generalized least squares (`gls`) |  | likelihood ratio \\\chi^2\\ (refit by ML) | *AIC* |
| Bayesian models (`stanreg`, `brmsfit`) | Bayesian *R*^2^ | none | ELPD and LOOIC |

With other standard errors (`vcov`), lists of models have Wald tests
instead of the tests above, from the same covariance matrix as the
standard errors of the coefficients: *F* for `lm`, `ivreg`, `fixest`,
and `plm` models and for `glm` models with an estimated dispersion, and
\\\chi^2\\ for other `glm` models and for ordinal, parametric survival,
Tobit, `gls`, zero-inflated, and hurdle models. The tests of
multivariate, `lmrob`, `glmrob`, and mixed models (except `clmm`) do not
use `vcov`, as the note says.

Which values of `vcov` a model can use depends on the model. Names such
as `"HC3"` need a model that the sandwich package supports: `lm`, `glm`,
`ivreg`, and multivariate models (and `fixest` and `plm` models, with
their own packages). A formula (e.g., `vcov = ~school`) gives
cluster-robust standard errors, from
[`sandwich::vcovCL()`](https://zeileis.codeberg.page/sandwich/reference/vcovCL.html),
for these models and for `polr`, `clm`, zero-inflated, and hurdle
models. (For `plm` models, which are clustered by unit, use a name such
as `"HC1"`.) Other models that use `vcov`, such as `clmm`, `survreg`,
Tobit, and `gls` models, need a covariance matrix or, in lists, a
function that computes one from a model.

Lists of models of different outcomes (e.g., the same predictors of
several outcomes) or of different samples (e.g., a model for men and one
for women) show the fit of each model, without changes in fit or tests,
as the note says. Name the list to label the models (e.g.,
`list(Reading = m1, Math = m2)`). So do lists of models that were fit to
different cases, usually because a predictor has missing values, with a
warning. To compare them, fit them to the same cases.

Lists of different kinds of models also show the fit of each model,
without changes in fit or tests. Such models are not nested, or have
likelihoods that cannot be compared (e.g., a Cox model and a parametric
survival model, `lm` and `lmrob` models, a model with and one without
random effects, or `glm` models with different links). Poisson and
negative binomial models can be tested against each other. Give
`performance_parameters` to choose the statistics yourself.

For `glm` objects (including
[`MASS::glm.nb`](https://rdrr.io/pkg/MASS/man/glm.nb.html)), the test
statistic is *z* for families with a fixed dispersion parameter
(binomial, Poisson, negative binomial) and *t* for families with an
estimated dispersion parameter (Gaussian, Gamma, inverse Gaussian, quasi
families). Whichever statistic applies is displayed. The exponentiated
coefficient column (`Exp_Coefficient`) is labeled *OR* for logit links,
*IRR* for log links in count models (Poisson, quasi-Poisson, negative
binomial), *RR* for log links in binomial models, and Exp(*B*)
otherwise.

For `aov` models (including repeated-measures models with an `Error()`
term) and `afex` models, `apa_parameters()` returns the ANOVA table from
[`apa_anova()`](https://wjschne.github.io/apa7/reference/apa_anova.md).
`predictor_parameters` and `t_with_df` are ignored, and other arguments
in `...` (e.g., `effect_size`, `type`) are passed to
[`apa_anova()`](https://wjschne.github.io/apa7/reference/apa_anova.md).
To display regression coefficients instead, refit the model with
[`stats::lm()`](https://rdrr.io/r/stats/lm.html).

For Bayesian regression models fit with `rstanarm` (`stanreg`) or `brms`
(`brmsfit`), the table shows each coefficient's posterior median
(*Mdn*), its 95% equal-tailed credible interval (CrI), and its
probability of direction (*pd*, the proportion of the posterior with the
median's sign; Makowski et al., 2019), computed by the parameters and
bayestestR packages. Add `"ROPE_Percentage"` (the percentage of the
posterior in the region of practical equivalence), `"Rhat"`,
`"ESS_tail"`, or `"ESS_bulk"` to `predictor_parameters` to show them.
[`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
names the model and package, the chains, iterations, and warmup, and the
prior of each coefficient, says whether the chains converged (all
\\\hat{R}\\ \\\le\\ 1.01 and tail effective sample sizes \\\ge\\ 400; a
warning is given when they did not), and gives *N*. Coefficients of
models with a link function (e.g., logistic regression) are on the link
scale. With a logit or log link, their exponentiated posterior medians
are shown too (`exponentiate`), labeled as for `glm` models (e.g.,
*OR*); add `"Exp_CI"` for their credible intervals. Since exponentiating
is monotonic, these are the medians and limits of the exponentiated
posterior.

Ordinal models
([`rstanarm::stan_polr()`](https://mc-stan.org/rstanarm/reference/stan_polr.html)
and
[`brms::cumulative()`](https://paulbuerkner.com/brms/reference/brmsfamily.html))
show their thresholds after the predictors, without *pd* or odds ratios.
If a `brms` model has predictors of other parameters (e.g., of `sigma`),
the note says that their coefficients are not shown. It also says so of
smooth terms, of which `brms` tables show only the linear part. In
`brms` models with several outcomes, each coefficient's name begins with
its outcome. Models fit with `algorithm = "optimizing"` have no table.

For Bayesian mixed models (e.g.,
[`rstanarm::stan_lmer()`](https://mc-stan.org/rstanarm/reference/stan_glmer.html),
or `brms` models with group-level terms), the random effects are shown
below the fixed effects as for `lme4` models (`random`,
`effect_headings`, and `random_scale`), with the posterior median and
credible interval of each standard deviation and correlation (and of the
residual standard deviation of linear models), or, with
`random_scale = "variance"`, of each variance and covariance. The
convergence check covers the random effects too, and *N* gives the
number of clusters.

For beta regression models
([`betareg::betareg`](https://rdrr.io/pkg/betareg/man/betareg.html)),
which model outcomes between 0 and 1 (e.g., proportions), the mean model
and the precision model (\\\phi\\) are each introduced by a heading row
("Mean model" and "Precision model"). Coefficients are tested with Wald
*z* tests. With a logit link for the mean (the default), mean
coefficients are log odds of the mean proportion, and their
exponentiated values (shown by default) are odds ratios, labeled *OR*.
Precision coefficients are not exponentiated. Higher precision means
less variability around the mean. A constant precision (a model without
a `|` part, as in `y ~ x`) is shown as one \\\phi\\ row with its
estimate and standard error, without a test.
[`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
names the links and gives the number of cases.

For ordinal mixed models (cumulative link mixed models fit with
[`ordinal::clmm()`](https://rdrr.io/pkg/ordinal/man/clmm.html)), the
predictors and thresholds are displayed as for
[`ordinal::clm()`](https://rdrr.io/pkg/ordinal/man/clm.html) models:
Wald *z* tests, cumulative odds ratios (*OR*) for logit links, and
thresholds (cutpoints) below the predictors, without tests. The random
effects are displayed as for `lme4` models, under a "Random effects"
heading (see `random`, `effect_headings`, and `random_scale`). Models
fit with the older
[`ordinal::clmm2()`](https://rdrr.io/pkg/ordinal/man/clmmOld.html) are
not supported.

For mixed-effects Cox models
([`coxme::coxme`](https://rdrr.io/pkg/coxme/man/coxme.html)), fixed
effects are shown as for Cox models (log hazard ratios with Wald *z*
tests, and hazard ratios, *HR*, by default), and random effects as for
`lme4` models: the standard deviations (*SD*) and correlations (*r*) of
the log hazard across clusters, or with `random_scale = "variance"`,
variances and covariances. Cox models have no residual.
[`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
names the model and gives the numbers of cases, events, and clusters.

For linear models with robust standard errors fit with
[`estimatr::lm_robust()`](https://declaredesign.org/r/estimatr/reference/lm_robust.html),
the table shows the coefficients with the standard errors, degrees of
freedom, and *p*-values that estimatr computed, and confidence intervals
at the level of `ci` (`0.95` by default). The type of standard errors is
set when fitting the model (`se_type`), so `vcov` is ignored. With
clustered standard errors of type CR2 (estimatr's default for clustered
data), each coefficient's *t* test has its own Bell-McCaffrey degrees of
freedom, so the *df* are shown in a column.
[`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
names the type of standard errors, the clustering variable and its
number of clusters, the absorbed fixed effects, and the weights. In
lists of models, the change in *R*^2^ is tested with a robust Wald *F*
test of the added coefficients, from each model's covariance matrix,
with the number of clusters minus 1 as its denominator degrees of
freedom when standard errors are clustered.

For fixed-effects regressions fit with the fixest package (`feols()`,
`feglm()`, and `fepois()`), the table has the layout of `lm` tables, or
of `glm` tables for generalized linear models (with exponentiated
coefficients for logit and log links). The fixed effects are absorbed,
so they have no rows;
[`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
names them and their numbers of levels. The note says how the standard
errors were computed (e.g., clustered by school), from the model or from
`vcov` (e.g., `vcov = ~school`), which is passed to
[`parameters::model_parameters()`](https://easystats.github.io/parameters/reference/model_parameters.html),
and how many observations fixest dropped because their fixed-effect
groups could not be estimated. Models with an instrument part
(`y ~ x | fe | endogenous ~ instruments`) are two-stage least squares
regressions, described as for `ivreg` models. Standardized coefficients
are not available. Lists of models are compared with Wald *F* tests of
the coefficients each model adds to the previous one (from
[`fixest::wald()`](https://lrberge.github.io/fixest/reference/wald.html)),
when they have the same fixed effects.

A `fixest_multi` object, from one fixest call with several outcomes
(`feols(c(y1, y2) ~ x)`), samples (`split = ~group`), or right-hand
sides (`csw()`, `sw()`), is shown as a list of models named for what
differs: the outcome (e.g., "Reading"), the sample (e.g., "Gender:
Male"), or "Model 1", "Model 2", and so on for right-hand sides. Models
that differ in their right-hand sides are compared as other lists of
fixest models, with Wald *F* tests of the coefficients each model adds.
Models of different outcomes or samples are not nested, so they are
shown with their fit statistics and without tests. Objects in which more
than one of these differs give an error that shows how to select part of
them (e.g., `fit[lhs = "reading"]`).

For generalized additive models fit with
[`mgcv::gam()`](https://rdrr.io/pkg/mgcv/man/gam.html) or
[`mgcv::bam()`](https://rdrr.io/pkg/mgcv/man/bam.html), the table has
the parametric terms (coefficients, standard errors, and their *t* or
*z* tests) and the smooth terms (effective degrees of freedom and their
approximate *F* or \\\chi^2\\ tests), as reported by
[`summary()`](https://rdrr.io/r/base/summary.html), under the headings
"Parametric terms" and "Smooth terms". Smooth terms are labeled by their
type and variables (e.g., "s(Age)" or "te(Longitude, Latitude)"), and
smooths of a factor-by variable are labeled by level (e.g., "s(Age):
Group = Treatment"). Coefficients of log and logit links are
exponentiated by default, as for
[`stats::glm()`](https://rdrr.io/r/stats/glm.html) models.
[`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
names the method used to estimate the smoothing parameters.

For generalized estimating equations fit with
[`geepack::geeglm()`](https://rdrr.io/pkg/geepack/man/geeglm.html),
coefficients are shown as for `glm` models, with exponentiated
coefficients for logit and log links, and tested with Wald *z* tests
(*z*^2^ is geepack's Wald statistic). Standard errors are geepack's
robust (sandwich) estimates, or its jackknife estimates if the model was
fit with them (`std.err`). The estimated parameters of the working
correlation are shown below the coefficients, with their standard errors
but no tests (`correlation_rows`; when they are not shown, a single
\\\alpha\\ is given in the note).
[`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
names the link, the working correlation, the kind of standard errors,
and the numbers of observations and clusters. Lists of models are
compared with Wald tests of the terms added to the previous model (from
geepack's [`anova()`](https://rdrr.io/r/stats/anova.html)) and by QIC,
because GEE models have no likelihood.

Generalized estimating equations fit with
[`gee::gee()`](https://rdrr.io/pkg/gee/man/gee.html) get the table of
[`geepack::geeglm()`](https://rdrr.io/pkg/geepack/man/geeglm.html)
models, with robust (sandwich) standard errors by default
(`se = "naive"` for gee's model-based ones) and Wald *z* tests. gee does
not estimate standard errors of the working correlation, so its rows
show the estimates only. Lists of models are compared with Wald
\\\chi^2\\ tests of the coefficients each model adds, from the
covariance matrix of the larger model (as geepack's
[`anova()`](https://rdrr.io/r/stats/anova.html) does), and by QIC,
computed as [`geepack::QIC()`](https://rdrr.io/pkg/geepack/man/QIC.html)
computes it (Pan, 2001).

For generalized least squares models fit with
[`nlme::gls()`](https://rdrr.io/pkg/nlme/man/gls.html) (e.g., repeated
measures with correlated or unequal residual variances, without random
effects), coefficients are tested with *t* tests, as in linear
regression. As in tables of
[`nlme::lme`](https://rdrr.io/pkg/nlme/man/lme.html) models, the
residual *SD* and the parameters of the residual structure (e.g., the
residual correlation, *SD* ratios of groups, or the power of a variance
function) are shown under a "Residual structure" heading below the fixed
effects.
[`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
names the estimation method (REML or ML), describes the correlation
structure (e.g., compound symmetry or first-order autoregression within
each subject) and the variance function, and gives *N* and the number of
clusters.

For instrumental-variable regressions fit by two-stage least squares
([`ivreg::ivreg()`](https://zeileis.github.io/ivreg/reference/ivreg.html),
or the older [`AER::ivreg()`](https://rdrr.io/pkg/AER/man/ivreg.html)),
the table has the layout of `lm` tables without standardized
coefficients, which the usual formula does not give for
instrumental-variable estimates.
[`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
names the instrumented (endogenous) predictors and their instruments.
Robust standard errors can be requested with `vcov` (e.g.,
`vcov = "HC1"`), which is passed to
[`parameters::model_parameters()`](https://easystats.github.io/parameters/reference/model_parameters.html).
[`apa_performance()`](https://wjschne.github.io/apa7/reference/apa_performance.md)
gives the tests of the instruments, and lists of models are compared
with Wald *F* tests of the coefficients each model adds to the previous
one, not with changes in *R*^2^, which are not valid for
instrumental-variable models. With `stage = "first"`, the table shows
the first-stage regressions instead: the regression of each instrumented
predictor on the instruments and the other predictors, under a heading
row for each instrumented predictor (for `fixest` models, with the same
fixed effects and standard errors as the model).

For structural equation models and confirmatory factor analyses fit with
`lavaan`, estimates come from
[`lavaan::standardizedSolution()`](https://rdrr.io/pkg/lavaan/man/standardizedSolution.html)
(`standardize = TRUE`, default) or
[`lavaan::parameterEstimates()`](https://rdrr.io/pkg/lavaan/man/parameterEstimates.html)
(`standardize = FALSE`). Each kind of parameter is introduced by a
heading row: "Factor loadings" (e.g., Visual \\\rightarrow\\ x1),
"Regressions" (e.g., Speed \\\leftarrow\\ Visual), "Correlations" (or
"Covariances", if unstandardized; e.g., Visual \\\leftrightarrow\\
Textual), and "Defined parameters" (e.g., indirect effects defined with
`:=`), followed, if requested, by variances, intercepts, and thresholds.
The default columns are the estimate, its standard error, and its
*p*-value; `"z"`, `"CI"`, and (with `standardize = TRUE`)
`"Coefficient"` for unstandardized estimates can be added to
`predictor_parameters`. The standard errors, tests, and intervals are of
the standardized estimates, so a warning is given if only the
unstandardized estimates are shown with them. Unstandardized parameters
fixed to set the scale of a factor (e.g., marker loadings fixed at 1)
are not tested. Variable names are shown as written in the model, with
the first letter capitalized and underscores replaced by spaces.

For multiple-group models (e.g., `group = "school"`), the groups are
shown side by side by default, with one row for each parameter and a
column spanner for each group, so that the groups can be compared row by
row. With `groups = "rows"`, each group has a heading row, with the
kinds of parameters indented below it. A defined parameter that uses the
labels of one group is shown with that group. One that combines groups
(e.g., the difference between two groups' paths) is shown in the first
group's columns, or under an "Across groups" heading.
[`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
gives the size of each group and names the parameters constrained to be
equal across groups (`group.equal`), and any exceptions
(`group.partial`). Standardized estimates of equal parameters can still
differ across groups, because standardization uses each group's
variances.

For path models with several outcomes, `outcomes = "columns"` makes a
table like those of several regressions side by side: a row for each
predictor, a column spanner for each outcome, and a row with each
outcome's \\R^2\\. Outcomes that predict other outcomes (e.g.,
mediators) are the last predictors. Only the regressions are shown, not
the other parameters (e.g., loadings, correlations, and indirect
effects), which are in the usual table (`outcomes = "rows"`). The
\\R^2\\ of an ordered outcome is that of the continuous variable assumed
to underlie it. This layout is for models of one group.

Logistic regressions fit with Firth's penalized likelihood
([`logistf::logistf()`](https://rdrr.io/pkg/logistf/man/logistf.html)),
which gives finite estimates when an outcome is rare or a predictor
separates the outcomes perfectly, show the tests and confidence
intervals of the model. By default, they are penalized likelihood ratio
\\\chi^2\\ tests with 1 degree of freedom and profile likelihood
intervals (Heinze & Schemper, 2002), so neither follows from the
coefficient and its standard error, as
[`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
says. Models fit with `pl = FALSE` have Wald tests and intervals. The
confidence interval of the odds ratio is shown by default, because odds
ratios from such data are often imprecise; with `exponentiate = FALSE`,
it is the interval of the coefficient. Its level is set when the model
is fit (`alpha`). `vcov` and standardized coefficients give an error. In
lists, the added terms are tested with penalized likelihood ratio tests,
with the penalty of the larger model. (apa7 does not use logistf's
[`anova()`](https://rdrr.io/r/stats/anova.html), which in version 1.26.1
gives wrong results when the outcome is a factor or an interaction is
added.) Models from
[`logistf::flic()`](https://rdrr.io/pkg/logistf/man/flic.html) and
[`logistf::flac()`](https://rdrr.io/pkg/logistf/man/flac.html), which
correct predicted probabilities, are not supported. Loading logistf
(1.26.1) also loads formula.tools, which makes some functions of other
packages fail or change their results (e.g.,
[`oneway.test()`](https://rdrr.io/r/stats/oneway.test.html),
[`afex::mixed()`](https://rdrr.io/pkg/afex/man/mixed.html), and ratios
from
[`marginaleffects::hypotheses()`](https://rdrr.io/pkg/marginaleffects/man/hypotheses.html)),
so run those in another R session.

For causal mediation analyses fit with
[`mediation::mediate()`](https://rdrr.io/pkg/mediation/man/mediate.html),
the table shows the indirect effect (the average causal mediation
effect, ACME), the direct effect (the average direct effect, ADE), the
total effect, and the proportion of the total effect that is mediated,
each with its confidence interval and *p*-value from the simulations
(quasi-Bayesian or bootstrap). When the indirect and direct effects
differ between the treatment and control conditions (e.g., with a
treatment-by-mediator interaction, or a logistic outcome model), they
are averaged over the conditions by default; `conditions = "separate"`
shows them for each condition.
[`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
names the treatment, mediator, and outcome, the treatment and control
values compared, how the confidence intervals were computed, and *N*.
For mediation estimated as defined parameters of a structural equation
model (e.g., `indirect := a*b` in lavaan), see the `lavaan` method.

For sensitivity analyses of causal mediation made with
[`mediation::medsens()`](https://rdrr.io/pkg/mediation/man/medsens.html),
the table shows, for each effect that was analyzed (the indirect effect,
the direct effect, or both), the values of the sensitivity parameters at
which the effect would be 0 (Imai et al., 2010): the correlation between
the residuals of the mediator and outcome models (\\\rho\\), and the
products of the proportions of the residual variance and of the total
variance of the mediator and the outcome that an unmeasured confounder
would have to explain. The larger these values, the more robust the
effect is to unmeasured confounding. The values are found on the grid of
\\\rho\\ given to `medsens()` (`rho.by`). An empty cell means that the
effect does not reach 0 anywhere on the grid.

For meta-analyses fit with
[`metafor::rma()`](https://wviechtb.github.io/metafor/reference/rma.uni.html)
(random-effects or equal-effects models, without or with moderators),
the table of a model without moderators has a row for each study,
labeled by the study labels (`slab`), with its effect size, confidence
interval, and percentage of the total weight, followed by the pooled
estimate under a rule. The column of effect sizes is named by the
measure given to
[`metafor::escalc()`](https://wviechtb.github.io/metafor/reference/escalc.html)
(e.g., *g* for standardized mean differences, *r* for correlations, and
*OR* for odds ratios).
[`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
names the measure and the model (including the estimator of \\\tau^2\\),
and gives the test of the pooled estimate, its prediction interval, and
the test of heterogeneity. The table of a meta-regression has the
intercept and moderators, as for other regression models.
[`apa_performance()`](https://wjschne.github.io/apa7/reference/apa_performance.md)
gives the heterogeneity statistics.

Multilevel meta-analyses fit with
[`metafor::rma.mv()`](https://wviechtb.github.io/metafor/reference/rma.mv.html)
(e.g., several effect sizes nested in studies, with
`random = ~ 1 | study / effect`) get the same tables, with a row for
each effect size.
[`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
names the levels and their numbers of units, and gives each level's
variance component (\\\sigma^2\\) and the multilevel \\I^2\\ (Cheung,
2014). Random effects with an `~ inner | outer` structure (e.g.,
correlated outcomes within studies) are not yet supported.

For regressions fit to each data set imputed with mice (a `mira` object,
from `with(imp, lm(...))` or `with(imp, glm(...))`), coefficients are
pooled across the imputed data sets with Rubin's rules (with
[`mice::pool()`](https://amices.org/mice/reference/pool.html)). The
table has the layout of `lm` or `glm` tables, with exponentiated
coefficients for logit and log links. Each coefficient is tested with a
*t* test on its own degrees of freedom, which are adjusted for small
samples (Barnard & Rubin, 1999), so the *df* are shown in their own
column. Confidence intervals (`"CI"`, `"Exp_CI"`) use the same *df*. Add
`"FMI"` to `predictor_parameters` to show each coefficient's fraction of
missing information. Standardized coefficients and robust standard
errors (`vcov`) are not available.
[`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
gives the number of imputed data sets, the pooling rules, and *N*. A
pooled object (`mipo`, from
[`mice::pool()`](https://amices.org/mice/reference/pool.html)) gives the
same table, but its note cannot name the link of `glm` analyses, so
exponentiated coefficients are added only with `exponentiate = TRUE`.
Lists of `mira` objects are compared with pooled Wald *F* tests of the
terms each model adds to the previous one
([`mice::D1()`](https://amices.org/mice/reference/D1.html); Li et al.,
1991). The test of one coefficient is the square of its *t* test, with
the same *df* and *p*. Tests of several coefficients are left out, with
a warning, when there are too few imputations for them (when the number
of coefficients times the number of imputations minus 1 is not more than
4).

Mixed models fit to each imputed data set (`with(imp, lme4::lmer(...))`
or `with(imp, lme4::glmer(...))`) have the layout of other mixed models,
with the same `random`, `effect_headings`, and `random_scale` arguments.
Models fit to data imputed by other packages (e.g., pan, jomo, or mitml)
can be converted with
[`mice::as.mira()`](https://amices.org/mice/reference/as.mira.html). For
`lmer` models, Rubin's rules start from the Kenward-Roger standard
errors and degrees of freedom of each data set (`ci_method = "kenward"`,
which requires the pbkrtest package), so that tests take the number of
clusters into account. `"satterthwaite"` (which requires lmerTest) is
faster with large data sets, and `"mice"` gives the results of
[`mice::pool()`](https://amices.org/mice/reference/pool.html), whose
degrees of freedom are based on the number of observations and can be
much too large for tests of cluster-level predictors and random slopes.
The pooled *df* are a little smaller than those of an ordinary `lmer`
table even when no data are missing. `glmer` models have large-sample
tests. Variances and covariances of the random effects are averaged
across the data sets, and standard deviations and correlations are
computed from the averages. In lists, the added fixed effects are tested
with the same standard errors as the coefficients. The denominator *df*
of a test of several combine those of Li et al. (1991) with the smallest
*df* that the coefficients would have without missing data. Models whose
random effects differ are not tested. Pooled objects (`mipo`) of `lmer`
models show only the fixed effects, with the *df* of
[`mice::pool()`](https://amices.org/mice/reference/pool.html).

For mixed models fit with `lme4` (`lmer` and `glmer`), fixed effects are
displayed as for `lm` and `glm` models. For linear mixed models, *t*
tests and confidence intervals use Kenward-Roger degrees of freedom by
default (`ci_method = "kenward"`, which requires the pbkrtest package),
or Satterthwaite's with more than 2,000 rows of data, for which
Kenward-Roger is slow; pass another `ci_method` (e.g.,
`"satterthwaite"`, which requires lmerTest, or `"wald"`) to change this.
When the degrees of freedom differ across fixed effects, they are shown
in a *df* column rather than in the *t* column header. Random-effect
rows show only the estimated standard deviation (*SD*) or correlation
(*r*), or with `random_scale = "variance"`, the variance (*Var*) or
covariance (*Cov*), grouped by cluster (grouping factor) under a
subheading for each cluster, with nested clusters named, e.g.,
"Classroom in School". The fixed and random effects are introduced by
heading rows (`effect_headings = TRUE`). The random-effects heading
names the statistic of the *SD* or variance rows (e.g., "Random effects
(*SD*)"), and correlation or covariance rows name their own (e.g., "*r*
(Constant, Days)").
[`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
defines the symbols.

For mixed models fit with
[`glmmTMB::glmmTMB()`](https://rdrr.io/pkg/glmmTMB/man/glmmTMB.html),
fixed effects are tested with *z* tests, and random effects are
displayed as for `lme4` models. Coefficients of log and logit links are
exponentiated by default (e.g., *IRR* for Poisson and negative binomial
models). When the model has a zero-inflation part (`ziformula`) or a
dispersion part (`dispformula`), each part is introduced by a heading
row ("Conditional model", "Zero-inflation model", or "Dispersion
model"), and only the conditional model's coefficients are
exponentiated. A dispersion parameter that is not modeled (i.e., without
a `dispformula`) is not displayed.

For linear mixed models fit with
[`nlme::lme()`](https://rdrr.io/pkg/nlme/man/lme.html), fixed effects
are tested with *t* tests whose degrees of freedom are computed by nlme
from the grouping levels at which each effect varies, and random effects
are displayed as for `lme4` models. Parameters of residual correlation
structures (`correlation`, e.g.,
[`nlme::corAR1()`](https://rdrr.io/pkg/nlme/man/corAR1.html)) and
variance functions (`weights`, e.g.,
[`nlme::varIdent()`](https://rdrr.io/pkg/nlme/man/varIdent.html)) are
displayed below the residual *SD*, and
[`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
names the structures.

For multivariate linear models, fit with
[`stats::lm()`](https://rdrr.io/r/stats/lm.html) and several outcomes
(`lm(cbind(y1, y2) ~ x)`, class `mlm`), each outcome's coefficients are
shown as for an `lm` model, under a heading row for each outcome (or
side by side, with `outcomes = "columns"`). The coefficients and their
tests are those of a separate regression of each outcome on the same
predictors, so they do not take the correlations among the outcomes into
account. For multivariate tests of each predictor, use
[`apa_anova()`](https://wjschne.github.io/apa7/reference/apa_anova.md).
Lists of nested multivariate models with the same outcomes are compared
with multivariate tests of the added terms: the approximate *F* of
Pillai's trace, from
[`stats::anova.mlm()`](https://rdrr.io/r/stats/anova.mlm.html).

For multinomial logistic regression models
([`nnet::multinom`](https://rdrr.io/pkg/nnet/man/multinom.html)), each
outcome category except the reference category (the first level of the
response) has its own block of coefficients, introduced by a heading row
such as "Part time vs. Not working". Coefficients are log odds of the
category relative to the reference category, tested with Wald *z* tests,
and their exponentiated values (shown by default) are odds ratios
relative to the reference category (sometimes called relative risk
ratios), labeled *OR*. To compare the categories with a different
reference, relevel the response (e.g., with
[`stats::relevel()`](https://rdrr.io/r/stats/relevel.html)) before
fitting the model.
[`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
names the reference category.

For ordinal regression models
([`MASS::polr`](https://rdrr.io/pkg/MASS/man/polr.html) and
[`ordinal::clm`](https://rdrr.io/pkg/ordinal/man/clm.html)),
coefficients are tested with Wald *z* tests. (`parameters` reports *t*
for `polr`, but the test is asymptotically normal, and `clm` reports *z*
for the same model.) With a logit link, exponentiated coefficients are
cumulative odds ratios, labeled *OR*. Threshold rows show only the
estimate, its standard error, and its confidence interval, because their
exponentiated values are not odds ratios, and testing whether a
threshold equals 0 is not meaningful. Confidence intervals (`"CI"`,
`"Exp_CI"`) are Wald *z* intervals, consistent with the *z* tests.

For panel regressions fit with
[`plm::plm()`](https://rdrr.io/pkg/plm/man/plm.html) (fixed-effects or
within, random-effects, pooled, first-difference, and between models),
the table has the layout of `lm` tables, with *t* tests, or *z* tests
for random-effects models, as plm computes them. The fixed effects of
within models are not estimated, so they have no rows;
[`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
names them, the estimator, and the numbers of units and periods. Robust
standard errors are requested with `vcov` and `vcov_args` (e.g.,
`vcov = "HC1"` for cluster-robust standard errors clustered by unit,
plm's default, or `vcov_args = list(cluster = "time")` to cluster by
period), and the note says how they were computed. Standardized
coefficients are not available. Lists of models are compared with Wald
*F* tests of the coefficients each model adds to the previous one, from
the covariance matrix that `vcov` gives, with the number of clusters
minus 1 as the denominator degrees of freedom when standard errors are
clustered. Models with instruments (`y ~ x | z`) are not supported.

For zero-inflated and hurdle count models fit with
[`pscl::zeroinfl()`](https://rdrr.io/pkg/pscl/man/zeroinfl.html) and
[`pscl::hurdle()`](https://rdrr.io/pkg/pscl/man/hurdle.html), the count
model and the zero model are each introduced by a heading row ("Count
model" and "Zero-inflation model" or "Zero hurdle model"); with
`component_headings = FALSE`, the zero model's coefficients are labeled
"Zero-inflation: " or "Zero hurdle: " instead. Coefficients are tested
with Wald *z* tests. Only the count model's coefficients are
exponentiated (by default), giving incidence rate ratios (*IRR*),
because the zero model has a different link and meaning. In a
zero-inflated model, the zero model predicts excess zeros (zeros not
produced by the count model); in a hurdle model, it predicts whether the
count is greater than zero.
[`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
says which, names the count distribution, and gives the negative
binomial dispersion parameter (\\\theta\\).

For quantile regression models
([`quantreg::rq`](https://rdrr.io/pkg/quantreg/man/rq.html)),
coefficients are the change in a quantile of the outcome (e.g., the
median, with `tau = .5`) per unit of the predictor, tested with *t*
tests of the coefficient divided by its standard error (see `se`).
[`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
names the quantile and the kind of standard errors. Models with several
quantiles show the estimates of each quantile side by side (see
`quantiles`).

Robust linear mixed models fit with
[`robustlmm::rlmer()`](https://rdrr.io/pkg/robustlmm/man/rlmer.html) get
the table of [`lme4::lmer()`](https://rdrr.io/pkg/lme4/man/lmer.html)
models: fixed effects, and then random effects. Observations and
clusters with unusual values have less weight in the estimates.
Coefficients have *t* tests with robustlmm's robust Satterthwaite
degrees of freedom, whatever the size of the data set (robustlmm's
[`summary()`](https://rdrr.io/r/base/summary.html) leaves them out for
larger ones). Computing them takes seconds for a few hundred cases, but
many minutes for models with correlated random effects (e.g.,
`(x | group)`) and for thousands of cases, once for each model.
`ci_method = "wald"` gives *z* tests without the wait, whose *p*-values
can be too small with few clusters. Fitting the model with
`method = "DASvar"` is also faster. If the degrees of freedom are not
available (e.g., with crossed random slopes), the table has *z* tests,
with a warning and a sentence in the note. With fewer than about 20
clusters, the degrees of freedom are imprecise, so *p*-values near .05
deserve caution.
[`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
names the estimator and gives the number of observations and clusters
whose robustness weights are below .10. `vcov` gives an error, and there
is no
[`apa_anova()`](https://wjschne.github.io/apa7/reference/apa_anova.md)
table.

Regression models fit with the rms package
([`rms::ols()`](https://rdrr.io/pkg/rms/man/ols.html),
[`rms::lrm()`](https://rdrr.io/pkg/rms/man/lrm.html), and
[`rms::orm()`](https://rdrr.io/pkg/rms/man/orm.html)) are refit with the
functions whose tables apa7 makes
([`stats::lm()`](https://rdrr.io/r/stats/lm.html), a binomial
[`stats::glm()`](https://rdrr.io/r/stats/glm.html), or
[`ordinal::clm()`](https://rdrr.io/pkg/ordinal/man/clm.html) for ordinal
outcomes), which give the same estimates, and get those tables. The note
says that the model was fit with rms. rms writes ordinal models for the
probability of a response at or above each level, so the thresholds in
the table (from `clm()`, for a response at or below each level) are the
negatives of the intercepts that rms reports; the slopes are the same.
Penalized models and terms that rms builds itself (e.g., `rcs()`,
`pol()`, `lsp()`, and `strat()`) give an error.

For robust regression models
([`MASS::rlm`](https://rdrr.io/pkg/MASS/man/rlm.html) and
[`robustbase::lmrob`](https://rdrr.io/pkg/robustbase/man/lmrob.html)),
coefficients are tested with *t* tests, as in linear regression, but
cases with large residuals get less weight. Standardized coefficients
are not shown by default, because standardizing with the ordinary
standard deviations does not match a robust fit.
[`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
names the estimator and its weight function (e.g., MM-estimation with
bisquare weights), says how the standard errors were computed, and gives
*N* and the number of cases whose weights are below .10, which have
almost no influence on the estimates. For `rlm`, the *p*-values are
computed by the parameters package, because MASS gives none.

Robust generalized linear models fit with
[`robustbase::glmrob()`](https://rdrr.io/pkg/robustbase/man/glmrob.html)
(by its default method, Mallows quasi-likelihood estimation,
`method = "Mqle"`) get the table of `glm` models: coefficients with
robust standard errors and Wald *z* tests, and exponentiated
coefficients for logit and log links (e.g., odds ratios for robust
logistic regressions).
[`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
names the estimator, its Huber weights and tuning constant, the weights
for the predictors (if any), and the number of cases whose robustness
weights are below .10. The models have no likelihood, so they have no
fit statistics, and lists of them are compared with robust Wald tests
([`robustbase::anova.glmrob()`](https://rdrr.io/pkg/robustbase/man/anova.glmrob.html)).
The other methods of `glmrob()` (`"BY"`, `"WBY"`, and `"MT"`) give an
error.

For survey-weighted generalized linear models
([`survey::svyglm`](https://rdrr.io/pkg/survey/man/svyglm.html)),
coefficients are shown as for `glm` models, with exponentiated
coefficients for logit and log links. Standard errors are design-based:
Taylor series linearization estimates or, for designs with replicate
weights
([`survey::svrepdesign()`](https://rdrr.io/pkg/survey/man/svrepdesign.html)
or
[`survey::as.svrepdesign()`](https://rdrr.io/pkg/survey/man/as.svrepdesign.html)),
replicate estimates. Coefficients are tested with *t* tests on the
design's degrees of freedom.
[`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
names the link, describes the design (strata, primary sampling units,
stages, weights, and finite population correction) and how the standard
errors were estimated, and gives the number of observations and the sum
of their weights. Standardized coefficients are not available, because
standardizing with unweighted standard deviations would not fit a
weighted model. Lists of models are compared with design-based Wald *F*
tests of the terms each model adds to the previous one (from
[`survey::regTermTest()`](https://rdrr.io/pkg/survey/man/regTermTest.html)),
because survey-weighted models have no likelihood.

For survey-weighted ordinal regression models
([`survey::svyolr`](https://rdrr.io/pkg/survey/man/svyolr.html),
cumulative link models such as proportional odds logistic regression),
coefficients and thresholds are shown as for `polr` models, with
cumulative odds ratios (*OR*) for a logit link and threshold rows that
show only the estimate, its standard error, and its confidence interval.
The estimates and their design-based standard errors come from
`summary(fit)`, and coefficients are tested with *t* tests on the
design's degrees of freedom (the `parameters` package does not compute
these tests correctly for `svyolr` models).
[`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
describes the design as for `svyglm` models.
[`apa_anova()`](https://wjschne.github.io/apa7/reference/apa_anova.md)
tests each term, and lists of models are compared with design-based Wald
*F* tests of the added terms.

For survey-weighted Cox proportional hazards models
([`survey::svycoxph`](https://rdrr.io/pkg/survey/man/svycoxph.html)),
coefficients are shown as for `coxph` models: log hazard ratios with
their exponentiated values, hazard ratios (*HR*), tested with *z* tests
(as [`summary()`](https://rdrr.io/r/base/summary.html) of the model
tests them). Standard errors are design-based, as for `svyglm` models,
and [`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
describes the design and gives the number of cases, the sum of their
weights, and the number of events. Lists of models are compared by the
concordance and design-based Wald *F* tests of the added terms (from
[`survey::regTermTest()`](https://rdrr.io/pkg/survey/man/regTermTest.html)).

For Cox proportional hazards models
([`survival::coxph`](https://rdrr.io/pkg/survival/man/coxph.html)),
coefficients are log hazard ratios, tested with Wald *z* tests, and
their exponentiated values (shown by default) are hazard ratios, labeled
*HR*. A hazard ratio above 1 means that the event happens sooner (at a
higher rate) as the predictor increases. The model has no intercept.
[`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
names the model and gives the number of cases and of events.

Conditional logistic regressions
([`survival::clogit`](https://rdrr.io/pkg/survival/man/clogit.html)),
which compare cases with the controls matched to them, get the table of
Cox models, but their exponentiated coefficients are odds ratios,
labeled *OR*.
[`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
names the variable that defines the matched sets and gives the numbers
of observations, matched sets, and cases. Fit and comparisons are as for
Cox models, from the conditional likelihood.

Penalized Cox models (`coxph.penal`, from Cox models with
[`frailty()`](https://rdrr.io/pkg/survival/man/frailty.html) or
[`ridge()`](https://rdrr.io/pkg/survival/man/ridge.html) terms) show the
coefficients with survival's penalized standard errors and Wald *z*
tests. A frailty (random effect) has no coefficient, so
[`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
gives its distribution, its estimated variance, and its Wald test, with
survival's approximate degrees of freedom. Predictors in a
[`ridge()`](https://rdrr.io/pkg/survival/man/ridge.html) term are named
by their variables, and the note gives the penalty. Models with
[`pspline()`](https://rdrr.io/pkg/survival/man/pspline.html) terms give
an error. For mixed-effects Cox models,
[`coxme::coxme()`](https://rdrr.io/pkg/coxme/man/coxme.html) is the more
common choice.

For parametric survival models
([`survival::survreg`](https://rdrr.io/pkg/survival/man/survreg.html)),
which are accelerated failure time models for distributions of log time
(e.g., the default Weibull, exponential, log-normal, and log-logistic),
coefficients are changes in log survival time, tested with Wald *z*
tests, and their exponentiated values (shown by default) are time
ratios, labeled *TR*. A time ratio above 1 means that the event happens
later as the predictor increases, the opposite of a hazard ratio
above 1. The constant and the log of the scale parameter, `Log(scale)`,
are not exponentiated. The scale is tested only for Weibull models,
where a scale of 1 is the exponential model.
[`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
names the distribution and gives the number of cases and of events.

Parametric survival models fit with
[`rms::psm()`](https://rdrr.io/pkg/rms/man/psm.html) get the table of
[`survival::survreg`](https://rdrr.io/pkg/survival/man/survreg.html)
models, from the same estimates.

For Tobit models
([`AER::tobit()`](https://rdrr.io/pkg/AER/man/tobit.html),
[`censReg::censReg()`](https://rdrr.io/pkg/censReg/man/censReg.html),
and [`VGAM::vglm()`](https://rdrr.io/pkg/VGAM/man/vglm.html) with the
[`VGAM::tobit()`](https://rdrr.io/pkg/VGAM/man/tobit.html) family),
regressions of an outcome censored below, above, or both (e.g., a test
with floor or ceiling effects), coefficients are effects on the latent,
uncensored outcome, tested with Wald *z* tests. They are not
exponentiated, and the log of the residual standard deviation is left
out.
[`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
gives the number of observations and how many were censored at each
limit. Panel (random-effects) models from
[`censReg::censReg()`](https://rdrr.io/pkg/censReg/man/censReg.html),
`vglm` models of the standard deviation, and lists of `censReg` and
`vglm` models are not supported; fit the model with
[`AER::tobit()`](https://rdrr.io/pkg/AER/man/tobit.html) to compare
models.

For outcome models weighted for covariate balance with WeightIt
([`WeightIt::lm_weightit()`](https://ngreifer.github.io/WeightIt/reference/glm_weightit.html),
`glm_weightit()`, `ordinal_weightit()`, `multinom_weightit()`, and
`coxph_weightit()`), tables have the layout of the unweighted model.
Standard errors are those chosen when the model was fit (by default,
asymptotic standard errors that account for the estimation of the
weights), so `vcov` gives an error here; use the `vcov` and `cluster`
arguments of the WeightIt function instead. As in WeightIt's
[`summary()`](https://rdrr.io/r/base/summary.html), tests are Wald *z*
tests, also for linear models.
[`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
names the weighting method, the estimand (e.g., the average treatment
effect in the treated), and the kind of standard errors. Only the
treatment effect has a causal interpretation, which the note says when
coefficients of covariates are shown (`covariates = FALSE` leaves them
out). Odds, risk, and hazard ratios of models with covariates are
conditional on the covariates; for marginal effects, use
[`marginaleffects::avg_comparisons()`](https://rdrr.io/pkg/marginaleffects/man/comparisons.html)
with
[`apa_contrasts()`](https://wjschne.github.io/apa7/reference/apa_means.md).
For the balance of the covariates, use
[`apa_balance()`](https://wjschne.github.io/apa7/reference/apa_balance.md).
In lists, the added terms are tested with Wald \\\chi^2\\ tests
(WeightIt's [`anova()`](https://rdrr.io/r/stats/anova.html)), unless the
models have different weights.

## Other models

Each method was built and tested for particular kinds of models. A model
of another class that inherits a method (e.g., a model that is also a
`glm`) gets that method's table with a warning, once per session,
because its labels, tests, or note may not fit the model; check the
table before reporting it. Objects that no method handles give an error.
When the easystats packages support the model, the error suggests a
basic table without an apa7 note
(`parameters::model_parameters(fit) |> apa_format_columns() |> apa_flextable()`).
To ask for support of a model, open an issue at
<https://github.com/wjschne/apa7/issues>.

## Several models of each outcome

A named list of lists of models, such as
`list(Reading = list(r1, r2), Math = list(m1, m2))`, makes one table
with a heading for each list. With `models = "columns"`, each name is a
spanner over its models, and with `models = "rows"`, a heading above
them. Each model is compared only with the models of its own list. The
lists can also be of different samples.

Four models side by side fit on a portrait page if each has one column,
with `predictor_parameters = "Coefficient_SE"` (or `"Coefficient_CI"`,
which needs more room) and `starred = "Coefficient"`. Use a landscape
page for more. For
[`apa_text()`](https://wjschne.github.io/apa7/reference/apa_text.md),
name the list, the model, and the predictor (e.g.,
`c("Reading", "Model 2", "age")`).

## Predictors under headings

`predictor_headings` is a list named by the headings, which are shown as
written. Each element has the names of its predictors: a variable or
term of the model's formula (which covers all levels of a factor), an
interaction (e.g., `"age:sex"`), or one coefficient (e.g., `"sexMale"`).
A variable in only one term can stand for it (e.g., `"income"` for
`log(income)`).

Headings and their predictors are in the order of the list. The constant
and predictors that are not in the list go first, without a heading. In
models with several parts (e.g., the count and zero-inflation models of
[`pscl::zeroinfl()`](https://rdrr.io/pkg/pscl/man/zeroinfl.html)), each
part has the headings of its predictors. Random effects do not go under
these headings.

For lists of models, a predictor needs to be in only one of the models.
With models in rows, each model has the headings of its own predictors.

## Equivalence tests

With `equivalence`, the table of an
[`lm()`](https://rdrr.io/r/stats/lm.html),
[`glm()`](https://rdrr.io/r/stats/glm.html),
[`MASS::glm.nb()`](https://rdrr.io/pkg/MASS/man/glm.nb.html),
[`lme4::lmer()`](https://rdrr.io/pkg/lme4/man/lmer.html), or
[`lme4::glmer()`](https://rdrr.io/pkg/lme4/man/glmer.html) model adds a
test of whether a coefficient is too small to matter: two one-sided
tests (Schuirmann, 1987; Lakens, 2017) of whether it is above the lower
bound and below the upper bound. The column *p*~equiv~ has the larger of
their two *p*-values, so a small value supports equivalence. Choose the
bounds before seeing the data.

Coefficients can be in different units, so `equivalence` is a list named
by the predictors (e.g., `list(age = .5, group = 2)`), and only the
predictors that it names are tested. A name is a variable or term of the
model's formula (which covers all levels of a factor), or one
coefficient (e.g., `"groupB"`), whose bounds replace those of its term.
Models with one predictor do not need the name.

When the table shows exponentiated coefficients (e.g., odds ratios), the
bounds are ratios: `1.25` means ratios between 1/1.25 = 0.80 and 1.25.
The test is on the log scale. With `exponentiate = FALSE`, the bounds
are on the scale of *B*.

The table also gets a confidence interval of each coefficient, by
default a 90% interval (change it with `ci`), which is inside the bounds
exactly when *p*~equiv~ is less than .05. The tests use the standard
errors and degrees of freedom of the table, including robust standard
errors (`vcov`). For [`glm()`](https://rdrr.io/r/stats/glm.html) models,
the intervals are Wald intervals, because the profile likelihood
intervals that are shown otherwise can disagree with the test.

## References

Lakens, D. (2017). Equivalence tests: A practical primer for *t* tests,
correlations, and meta-analyses. *Social Psychological and Personality
Science, 8*(4), 355–362.
[doi:10.1177/1948550617697177](https://doi.org/10.1177/1948550617697177)

Schuirmann, D. J. (1987). A comparison of the two one-sided tests
procedure and the power approach for assessing the equivalence of
average bioavailability. *Journal of Pharmacokinetics and
Biopharmaceutics, 15*(6), 657–680.
[doi:10.1007/BF01068419](https://doi.org/10.1007/BF01068419)

Bürkner, P.-C. (2017). brms: An R package for Bayesian multilevel models
using Stan. *Journal of Statistical Software, 80*(1).
[doi:10.18637/jss.v080.i01](https://doi.org/10.18637/jss.v080.i01)

Makowski, D., Ben-Shachar, M. S., Chen, S. H. A., & Lüdecke, D. (2019).
Indices of effect existence and significance in the Bayesian framework.
*Frontiers in Psychology, 10*, 2767.
[doi:10.3389/fpsyg.2019.02767](https://doi.org/10.3389/fpsyg.2019.02767)

Goodrich, B., Gabry, J., Ali, I., & Brilleman, S. (2025). *rstanarm:
Bayesian applied regression modeling via Stan* (Version 2.32.2)
\[Computer software\]. <https://mc-stan.org/rstanarm/>

Ferrari, S. L. P., & Cribari-Neto, F. (2004). Beta regression for
modelling rates and proportions. *Journal of Applied Statistics, 31*(7),
799–815.
[doi:10.1080/0266476042000214501](https://doi.org/10.1080/0266476042000214501)

Smithson, M., & Verkuilen, J. (2006). A better lemon squeezer?
Maximum-likelihood regression with beta-distributed dependent variables.
*Psychological Methods, 11*(1), 54–71.
[doi:10.1037/1082-989X.11.1.54](https://doi.org/10.1037/1082-989X.11.1.54)

Therneau, T. M. (2024). *coxme: Mixed effects Cox models* (Version
2.2-22) \[Computer software\].
[doi:10.32614/CRAN.package.coxme](https://doi.org/10.32614/CRAN.package.coxme)

Pustejovsky, J. E., & Tipton, E. (2018). Small-sample methods for
cluster-robust variance estimation and hypothesis testing in fixed
effects models. *Journal of Business & Economic Statistics, 36*(4),
672–683.
[doi:10.1080/07350015.2016.1247004](https://doi.org/10.1080/07350015.2016.1247004)

Bergé, L., Butts, K., & McDermott, G. (2026). *fixest: A fast and
feature-rich framework for econometric estimations in R*
(arXiv:2601.21749). arXiv.
[doi:10.48550/arXiv.2601.21749](https://doi.org/10.48550/arXiv.2601.21749)

Halekoh, U., Højsgaard, S., & Yan, J. (2006). The R package geepack for
generalized estimating equations. *Journal of Statistical Software,
15*(2).
[doi:10.18637/jss.v015.i02](https://doi.org/10.18637/jss.v015.i02)

Liang, K.-Y., & Zeger, S. L. (1986). Longitudinal data analysis using
generalized linear models. *Biometrika, 73*(1), 13–22.
[doi:10.1093/biomet/73.1.13](https://doi.org/10.1093/biomet/73.1.13)

Pan, W. (2001). Akaike's information criterion in generalized estimating
equations. *Biometrics, 57*(1), 120–125.
[doi:10.1111/j.0006-341X.2001.00120.x](https://doi.org/10.1111/j.0006-341X.2001.00120.x)

Carey, V. J. (2026). *gee: Generalized estimation equation solver* (R
package version 4.13-31).
[doi:10.32614/CRAN.package.gee](https://doi.org/10.32614/CRAN.package.gee)

Fox, J., Kleiber, C., & Zeileis, A. (2026). *ivreg:
Instrumental-variables regression by '2SLS', '2SM', or '2SMM', with
diagnostics* (R package version 0.6-8).
[doi:10.32614/CRAN.package.ivreg](https://doi.org/10.32614/CRAN.package.ivreg)

Stock, J. H., & Yogo, M. (2005). Testing for weak instruments in linear
IV regression. In D. W. K. Andrews & J. H. Stock (Eds.), *Identification
and inference for econometric models* (pp. 80–108). Cambridge University
Press.
[doi:10.1017/CBO9780511614491.006](https://doi.org/10.1017/CBO9780511614491.006)

Firth, D. (1993). Bias reduction of maximum likelihood estimates.
*Biometrika, 80*(1), 27–38.
[doi:10.1093/biomet/80.1.27](https://doi.org/10.1093/biomet/80.1.27)

Heinze, G., & Schemper, M. (2002). A solution to the problem of
separation in logistic regression. *Statistics in Medicine, 21*(16),
2409–2419. [doi:10.1002/sim.1047](https://doi.org/10.1002/sim.1047)

Imai, K., Keele, L., & Tingley, D. (2010). A general approach to causal
mediation analysis. *Psychological Methods, 15*(4), 309–334.
[doi:10.1037/a0020761](https://doi.org/10.1037/a0020761)

Tingley, D., Yamamoto, T., Hirose, K., Keele, L., & Imai, K. (2014).
mediation: R package for causal mediation analysis. *Journal of
Statistical Software, 59*(5).
[doi:10.18637/jss.v059.i05](https://doi.org/10.18637/jss.v059.i05)

Cheung, M. W.-L. (2014). Modeling dependent effect sizes with
three-level meta-analyses: A structural equation modeling approach.
*Psychological Methods, 19*(2), 211–229.
[doi:10.1037/a0032968](https://doi.org/10.1037/a0032968)

DerSimonian, R., & Laird, N. (1986). Meta-analysis in clinical trials.
*Controlled Clinical Trials, 7*(3), 177–188.
[doi:10.1016/0197-2456(86)90046-2](https://doi.org/10.1016/0197-2456%2886%2990046-2)

Knapp, G., & Hartung, J. (2003). Improved tests for a random effects
meta-regression with a single covariate. *Statistics in Medicine,
22*(17), 2693–2710.
[doi:10.1002/sim.1482](https://doi.org/10.1002/sim.1482)

Barnard, J., & Rubin, D. B. (1999). Small-sample degrees of freedom with
multiple imputation. *Biometrika, 86*(4), 948–955.
[doi:10.1093/biomet/86.4.948](https://doi.org/10.1093/biomet/86.4.948)

Kenward, M. G., & Roger, J. H. (1997). Small sample inference for fixed
effects from restricted maximum likelihood. *Biometrics, 53*(3),
983–997. [doi:10.2307/2533558](https://doi.org/10.2307/2533558)

Li, K. H., Raghunathan, T. E., & Rubin, D. B. (1991). Large-sample
significance levels from multiply imputed data using moment-based
statistics and an *F* reference distribution. *Journal of the American
Statistical Association, 86*(416), 1065–1073.
[doi:10.1080/01621459.1991.10475152](https://doi.org/10.1080/01621459.1991.10475152)

Nakagawa, S., & Schielzeth, H. (2013). A general and simple method for
obtaining \\R^2\\ from generalized linear mixed-effects models. *Methods
in Ecology and Evolution, 4*(2), 133–142.
[doi:10.1111/j.2041-210x.2012.00261.x](https://doi.org/10.1111/j.2041-210x.2012.00261.x)

Rubin, D. B. (1987). *Multiple imputation for nonresponse in surveys*.
Wiley.
[doi:10.1002/9780470316696](https://doi.org/10.1002/9780470316696)

van Buuren, S., & Groothuis-Oudshoorn, K. (2011). mice: Multivariate
imputation by chained equations in R. *Journal of Statistical Software,
45*(3), 1–67.
[doi:10.18637/jss.v045.i03](https://doi.org/10.18637/jss.v045.i03)

Croissant, Y., & Millo, G. (2008). Panel data econometrics in R: The plm
package. *Journal of Statistical Software, 27*(2), 1–43.
[doi:10.18637/jss.v027.i02](https://doi.org/10.18637/jss.v027.i02)

Hendricks, W., & Koenker, R. (1992). Hierarchical spline models for
conditional quantiles and the demand for electricity. *Journal of the
American Statistical Association, 87*(417), 58–68.
[doi:10.1080/01621459.1992.10475175](https://doi.org/10.1080/01621459.1992.10475175)

Koenker, R., & Bassett, G. (1978). Regression quantiles. *Econometrica,
46*(1), 33–50. [doi:10.2307/1913643](https://doi.org/10.2307/1913643)

Koenker, R., & Machado, J. A. F. (1999). Goodness of fit and related
inference processes for quantile regression. *Journal of the American
Statistical Association, 94*(448), 1296–1310.
[doi:10.1080/01621459.1999.10473882](https://doi.org/10.1080/01621459.1999.10473882)

Koller, M. (2016). robustlmm: An R package for robust estimation of
linear mixed-effects models. *Journal of Statistical Software, 75*(6),
1–24. [doi:10.18637/jss.v075.i06](https://doi.org/10.18637/jss.v075.i06)

Harrell, F. E., Jr. (2026). *rms: Regression modeling strategies* (R
package version 8.3.0) \[Computer software\].
[doi:10.32614/CRAN.package.rms](https://doi.org/10.32614/CRAN.package.rms)

Huber, P. J. (1964). Robust estimation of a location parameter. *The
Annals of Mathematical Statistics, 35*(1), 73–101.
[doi:10.1214/aoms/1177703732](https://doi.org/10.1214/aoms/1177703732)

Renaud, O., & Victoria-Feser, M.-P. (2010). A robust coefficient of
determination for regression. *Journal of Statistical Planning and
Inference, 140*(7), 1852–1862.
[doi:10.1016/j.jspi.2010.01.008](https://doi.org/10.1016/j.jspi.2010.01.008)

Yohai, V. J. (1987). High breakdown-point and high efficiency robust
estimates for regression. *The Annals of Statistics, 15*(2), 642–656.
[doi:10.1214/aos/1176350366](https://doi.org/10.1214/aos/1176350366)

Cantoni, E., & Ronchetti, E. (2001). Robust inference for generalized
linear models. *Journal of the American Statistical Association,
96*(455), 1022–1030.
[doi:10.1198/016214501753209004](https://doi.org/10.1198/016214501753209004)

Lumley, T. (2004). Analysis of complex survey samples. *Journal of
Statistical Software, 9*(8), 1–19.
[doi:10.18637/jss.v009.i08](https://doi.org/10.18637/jss.v009.i08)

Lumley, T., & Scott, A. (2015). AIC and BIC for modeling with complex
survey data. *Journal of Survey Statistics and Methodology, 3*(1), 1–18.
[doi:10.1093/jssam/smu021](https://doi.org/10.1093/jssam/smu021)

Cox, D. R. (1972). Regression models and life-tables. *Journal of the
Royal Statistical Society: Series B (Methodological), 34*(2), 187–202.
[doi:10.1111/j.2517-6161.1972.tb00899.x](https://doi.org/10.1111/j.2517-6161.1972.tb00899.x)

Harrell, F. E., Califf, R. M., Pryor, D. B., Lee, K. L., & Rosati, R. A.
(1982). Evaluating the yield of medical tests. *JAMA, 247*(18),
2543–2546.
[doi:10.1001/jama.1982.03320430047030](https://doi.org/10.1001/jama.1982.03320430047030)

Wei, L. J. (1992). The accelerated failure time model: A useful
alternative to the Cox regression model in survival analysis.
*Statistics in Medicine, 11*(14–15), 1871–1879.
[doi:10.1002/sim.4780111409](https://doi.org/10.1002/sim.4780111409)

Tobin, J. (1958). Estimation of relationships for limited dependent
variables. *Econometrica, 26*(1), 24–36.
[doi:10.2307/1907382](https://doi.org/10.2307/1907382)

Hainmueller, J. (2012). Entropy balancing for causal effects: A
multivariate reweighting method to produce balanced samples in
observational studies. *Political Analysis, 20*(1), 25–46.
[doi:10.1093/pan/mpr025](https://doi.org/10.1093/pan/mpr025)

Imai, K., & Ratkovic, M. (2014). Covariate balancing propensity score.
*Journal of the Royal Statistical Society Series B: Statistical
Methodology, 76*(1), 243–263.
[doi:10.1111/rssb.12027](https://doi.org/10.1111/rssb.12027)

Rosenbaum, P. R., & Rubin, D. B. (1983). The central role of the
propensity score in observational studies for causal effects.
*Biometrika, 70*(1), 41–55.
[doi:10.1093/biomet/70.1.41](https://doi.org/10.1093/biomet/70.1.41)

Greifer, N. (2026). *WeightIt: Weighting for covariate balance in
observational studies* (R package).
[doi:10.32614/CRAN.package.WeightIt](https://doi.org/10.32614/CRAN.package.WeightIt)

## Examples

``` r
lm(mpg ~ cyl + wt, data = mtcars) |>
   apa_parameters() |>
   apa_flextable()


.cl-d8bad469{}.cl-fd7caf76{font-family:'Times New Roman';font-size:12pt;font-weight:normal;font-style:normal;text-decoration:none;color:rgba(0, 0, 0, 1.00);background-color:transparent;}.cl-f148d26d{font-family:'Times New Roman';font-size:12pt;font-weight:normal;font-style:italic;text-decoration:none;color:rgba(0, 0, 0, 1.00);background-color:transparent;}.cl-0c8a4094{margin:0;text-align:center;border-bottom: 0 solid rgba(0, 0, 0, 1.00);border-top: 0 solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);padding-bottom:8pt;padding-top:8pt;padding-left:3pt;padding-right:3pt;line-height: 1.15;background-color:transparent;}.cl-ad1774ca{margin:0;text-align:left;border-bottom: 0 solid rgba(0, 0, 0, 1.00);border-top: 0 solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);padding-bottom:8pt;padding-top:8pt;padding-left:3pt;padding-right:3pt;line-height: 1.15;background-color:transparent;}.cl-d35ea292{margin:0;text-align:left;border-bottom: 0 solid rgba(0, 0, 0, 1.00);border-top: 0 solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);padding-bottom:8pt;padding-top:8pt;padding-left:24.7pt;padding-right:21.7pt;line-height: 1.15;background-color:transparent;}.cl-8dbfbcff{margin:0;text-align:left;border-bottom: 0 solid rgba(0, 0, 0, 1.00);border-top: 0 solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);padding-bottom:8pt;padding-top:8pt;padding-left:3pt;padding-right:3pt;line-height: 1.15;background-color:transparent;}.cl-7a9068f9{margin:0;text-align:center;border-bottom: 0 solid rgba(0, 0, 0, 1.00);border-top: 0 solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);padding-bottom:8pt;padding-top:8pt;padding-left:3pt;padding-right:3pt;line-height: 1.15;background-color:transparent;}.cl-d6fae38b{margin:0;text-align:left;border-bottom: 0 solid rgba(0, 0, 0, 1.00);border-top: 0 solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);padding-bottom:8pt;padding-top:8pt;padding-left:24.7pt;padding-right:21.7pt;line-height: 1.15;background-color:transparent;}.cl-f64cd92c{width:1.52in;background-color:transparent;vertical-align: top;border-bottom: 0.5pt solid rgba(0, 0, 0, 1.00);border-top: 0.5pt solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);margin-bottom:0;margin-top:0;margin-left:0;margin-right:0;}.cl-5142cfdb{width:1.073in;background-color:transparent;vertical-align: top;border-bottom: 0.5pt solid rgba(0, 0, 0, 1.00);border-top: 0.5pt solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);margin-bottom:0;margin-top:0;margin-left:0;margin-right:0;}.cl-454a5cee{width:0.87in;background-color:transparent;vertical-align: top;border-bottom: 0.5pt solid rgba(0, 0, 0, 1.00);border-top: 0.5pt solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);margin-bottom:0;margin-top:0;margin-left:0;margin-right:0;}.cl-01fd1ccc{width:0.893in;background-color:transparent;vertical-align: top;border-bottom: 0.5pt solid rgba(0, 0, 0, 1.00);border-top: 0.5pt solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);margin-bottom:0;margin-top:0;margin-left:0;margin-right:0;}.cl-d48697c5{width:1.52in;background-color:transparent;vertical-align: top;border-bottom: 0 solid rgba(0, 0, 0, 1.00);border-top: 0 solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);margin-bottom:0;margin-top:0;margin-left:0;margin-right:0;}.cl-30c3c808{width:1.073in;background-color:transparent;vertical-align: top;border-bottom: 0 solid rgba(0, 0, 0, 1.00);border-top: 0 solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);margin-bottom:0;margin-top:0;margin-left:0;margin-right:0;}.cl-800109ce{width:0.87in;background-color:transparent;vertical-align: top;border-bottom: 0 solid rgba(0, 0, 0, 1.00);border-top: 0 solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);margin-bottom:0;margin-top:0;margin-left:0;margin-right:0;}.cl-bcccd569{width:0.893in;background-color:transparent;vertical-align: top;border-bottom: 0 solid rgba(0, 0, 0, 1.00);border-top: 0 solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);margin-bottom:0;margin-top:0;margin-left:0;margin-right:0;}.cl-c82b0ca6{width:1.073in;background-color:transparent;vertical-align: top;border-bottom: 0 solid rgba(0, 0, 0, 1.00);border-top: 0 solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);margin-bottom:0;margin-top:0;margin-left:0;margin-right:0;}.cl-f4203d0c{width:1.52in;background-color:transparent;vertical-align: top;border-bottom: 0.5pt solid rgba(0, 0, 0, 1.00);border-top: 0 solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);margin-bottom:0;margin-top:0;margin-left:0;margin-right:0;}.cl-4aad9382{width:1.073in;background-color:transparent;vertical-align: top;border-bottom: 0.5pt solid rgba(0, 0, 0, 1.00);border-top: 0 solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);margin-bottom:0;margin-top:0;margin-left:0;margin-right:0;}.cl-7cd5ba8d{width:0.87in;background-color:transparent;vertical-align: top;border-bottom: 0.5pt solid rgba(0, 0, 0, 1.00);border-top: 0 solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);margin-bottom:0;margin-top:0;margin-left:0;margin-right:0;}.cl-31d51940{width:0.893in;background-color:transparent;vertical-align: top;border-bottom: 0.5pt solid rgba(0, 0, 0, 1.00);border-top: 0 solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);margin-bottom:0;margin-top:0;margin-left:0;margin-right:0;}.cl-5e9d89c6{width:1.073in;background-color:transparent;vertical-align: top;border-bottom: 0.5pt solid rgba(0, 0, 0, 1.00);border-top: 0 solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);margin-bottom:0;margin-top:0;margin-left:0;margin-right:0;}.apa7-nowrap-1-2-3-4-5 tbody td:nth-last-child(1):not([colspan]),.apa7-nowrap-1-2-3-4-5 tbody td:nth-last-child(2):not([colspan]),.apa7-nowrap-1-2-3-4-5 tbody td:nth-last-child(3):not([colspan]),.apa7-nowrap-1-2-3-4-5 tbody td:nth-last-child(4):not([colspan]),.apa7-nowrap-1-2-3-4-5 tbody td:nth-last-child(5):not([colspan]){white-space:nowrap;}


Variable
```
