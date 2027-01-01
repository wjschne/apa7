# apa7 Development Priorities

Working checklist for apa7 development. Check items off (`- [x]`) as they are finished, and add new items under the right section. Keep finished items in place until the next release, then move them to the **Done** section (and to NEWS.md).

Last reviewed: 2026-12-21

## Before the next CRAN release

- [x] Review `dev/ARCHITECTURE.md` against the code (every release; last 2026-12-31): the layer table, the places a model class touches, shared state in `the`, and the structural-debt list.
- [x] `apa7_defaults(number_formatter =)` and `apa7_defaults(trim_leading_zero =)` do not change the tables: the column formats copy the default formatters when the package is built (`formatter = the$number_formatter` in `the$columns`), so coefficient columns keep the default (checked 2026-12-24 with an `lm` table). Make the column formats call the current setting (e.g., `formatter = \(x, ...) the$number_formatter(x, ...)`), and add a test. Found while writing `dev/ARCHITECTURE.md`. Fixed 2026-12-25: the formats call `number_formatter_setting()` and `trim_leading_zero_setting()`.
- [x] Review `dev/CONVENTIONS.md` against the code, and decide or fix its open inconsistencies (every release; last 2026-12-31). Reviewed 2026-11-29: the clear departures were fixed (Pillai's *V* format, the `ci`, `exponentiate`, `fit`, and `performance_parameters` documentation, `match.arg()` for ARG-5, a `clmm` list test, and NEWS entries for changed output); rows 12–18 and 20 of the "Open inconsistencies" table were decided on 2026-11-30, and only 19 (CODE-4 file order) is left. Reviewed again 2026-12-20 for the work since 2026-12-14 (afex `mixed` ANOVA tables, Tobit and estimatr models, `apa_supported_models()`, and the new tests of `apa_htest()`): the clear departures were fixed (CODE-2 error calls, the `lm_robust` `ci` argument and fixed-effects note, `apa_supported_models()` limits, DOC-1 defaults, missing tests), and 29–33 were recorded as open. Reviewed 2026-12-14 for the work since 0.3.0: two bugs (a lost note sentence in combined *N* sentences, a tab in the LaTeX headers of the within *R*^2^), stars on Bayesian tables, the `svyglm` list defaults (TAB-7), columns-layout defaults, column formats (`medsens`, `WAIC`, the stacked `htest` CI, IV tests), references, help, NEWS, and missing tests were fixed; 26 (`apa_performance_comparison()` notes) was recorded as open for after the release, and resolved on 2026-12-21.
- [ ] Test against the easystats versions on CRAN (every release; last 2026-12-29: insight 1.8.0, parameters 0.32.0, performance 0.20.0, effectsize 1.0.3, modelbased 0.20.0, correlation 0.8.8, datawizard 1.5.0, bayestestR 0.20.0, see 0.16.0). Install newer versions in a separate library, run the full test suite with `R_LIBS` set to it, and compare `dev/snapshots.R` before and after. If an earlier version gives wrong results, require the new one in `DESCRIPTION`.

## easystats tables

### 1. ANOVA tables

- [ ] Revisit generalized η² CIs when the `effectsize` version after 1.0.3 is on CRAN: it fixes them ([easystats/effectsize#746](https://github.com/easystats/effectsize/pull/746)). Until then they're hidden, because they can exclude the point estimate

### 2. htest objects

Decision (2026-11-21): `apa_htest(data, formula, test)` runs the tests itself, because `htest` objects don't keep their data, so `effectsize` can't reliably find it (the formula interface never works, and Cohen's *d* silently falls back to an approximation from *t*).

- [x] **Equivalence tests, stage 1: `apa_htest()`** (done 2026-12-24): `equivalence` and `equivalence_units` for *t* tests, Pearson correlations, and their `htest` objects, with two one-sided tests computed by apa7 (`R/equivalence.R`), because of the bug in parameters listed under "Workarounds for easystats bugs".
  - In a simulation with the true difference exactly at a bound (20,000 data sets per design), 5% of the tests or fewer were significant at .05, with bounds in raw units and in standard deviations.
  - [x] Stage 2 (done 2026-12-24): coefficients in `apa_parameters()` (`lm`, `glm`, `negbin`, `lmer`, `glmer`; bounds named by predictor, ratios when the table shows ratios) and `apa_contrasts()` (also emmeans and marginaleffects output). In simulations with the true value at a bound, .046 of the tests of `lm()` coefficients (60 cases), .050 of `lmer()` coefficients (20 clusters), and .035, .048, and .053 of logistic coefficients (100, 300, and 1,000 cases) were significant at .05.
  - Not yet: lists of models, other model classes, `apa_slopes()`, and bounds of standardized coefficients. Bayesian models would need the ROPE instead.
- [x] **Robust tests of trimmed means (WRS2) in `apa_htest()`** (done 2026-12-21: `test = "yuen"` (independent or `Pair()`), `"t1way"`, and `"rmanova"`; `trim` argument; *&xi;* with bootstrap CI by default, `"akp"` for two groups; trimmed means *M*~t~; stacking).
  - Open: accept WRS2 objects (`yuen`, `yuend`, `t1way`, `rmanova`)? They keep no data, so the trimmed means would be missing, as for `htest` objects.
  - Not yet: `med1way`, `pb2gen`, and two-way designs (`t2way`, `bwtrim`).
- [x] **Post hoc tables: `apa_pairwise()`** (done 2026-12-21: `test = "t"` (default) and `"wilcoxon"`, with the effect sizes of `apa_htest()`, unadjusted CIs, and only the blocks observed in every condition; one row per pair, laid out like `apa_contrasts()`; `test = "yuen"` with `lincon()` intervals for independent groups and `rmmcp()` intervals for conditions in the same blocks; *t* and *df* computed with WRS2's formulas; `p_adjust` defaulting to `"hochberg"`, recorded in ARG-2; AKP's robust *d* per pair with a bootstrap CI, computed by apa7 for paired data because WRS2's `dep.effect()` gives only 95% intervals; intervals with infinite limits are left out and explained).
  - Article "Post Hoc Comparisons" (`vignettes/articles/posthoc.qmd`, done 2026-12-21), linked from the hypothesis tests article.
  - Several outcomes per table (done 2026-12-21): a heading row per outcome with its pairs indented, as `mlm` with `outcomes = "rows"`; *p*-values adjusted within each outcome; one *N*, or one per outcome when they differ.
- [x] **Robust linear mixed models (robustlmm)** (done 2026-12-24): `apa_parameters()` with robustlmm's Satterthwaite *t* tests (or `ci_method = "wald"`), `apa_performance()` (marginal and conditional *R*^2^ and ICC), lists and `apa_performance_comparison()` (robust Wald *F* tests), and `apa_text()`. Section "Outliers and robust models" of the multilevel article.
  - In a simulation with 12 clusters and no effects (802 fits), the false-positive rate at .05 for a predictor that varies between clusters was .034 with Satterthwaite *df* and .094 with *z* tests; for one that varies within clusters, .055 and .064.
  - Satterthwaite *df* are slow with correlated random effects (6 minutes for one model of 200 cases with `method = "DAStau"`, and more than 8 for 500 and 1,000). Decision (2026-12-24): keep them as the default, with a message.
  - parameters (0.32.0) tests these models with the residual *df*, so apa7 reads robustlmm's `summary()`.
  - Not yet: `vcov = ~cluster` (robustlmm has its own cluster-robust covariance, with its own *df*) and bootstrap intervals.
- [x] **Firth logistic regression (logistf)** (done 2026-12-23): `apa_parameters()` with the model's tests and the CI of the odds ratio, `apa_performance()` (Tjur's *R*^2^), lists and `apa_performance_comparison()` (penalized likelihood ratio tests), and `apa_text()`. Section "Rare outcomes and separation" of the regression article.
  - `anova()` in logistf 1.26.1 is wrong for factor outcomes (it reads them as 1 and 2) and leaves out added interactions whose coefficients it names in another order, so apa7 fits the smaller model itself (`logistf_lr_test()`), checked against a direct maximization of the penalized likelihood. A test fails when logistf fixes the first. Reported 2026-12-23: [georgheinze/logistf#82](https://github.com/georgheinze/logistf/issues/82).
  - `flic()` and `flac()` models give an error: they are for predicted probabilities, and `flic()` stores standard errors that do not match its tests.
  - logistf imports formula.tools, whose `as.character.formula()` breaks `stats::oneway.test()`, `afex::mixed()`, and survival's `anova()`, and changes ratios from `marginaleffects::hypotheses()` without warning, for the rest of the R session. apa7's Welch tests avoid it (`oneway_test()`), the help warns of it, and `test-logistf.R` removes the method when it ends.
  - Not yet: brglm2 (`glm(method = "brglmFit")`), whose models get the `glm` table with a warning, and whose lists have likelihood ratio tests, which do not suit bias-reduced estimates (Wald tests would).
- [x] **Agreement between raters: `apa_agreement()`** (done 2026-12-23): Cohen's, weighted, and Fleiss' kappa, and the six ICCs of Shrout and Fleiss (1979), with `apa_text()`. Article "Agreement Between Raters" (`vignettes/articles/agreement.qmd`).
  - psych does the ICCs (`lmer = FALSE`, because the mixed model turns negative values into 0) and Cohen's kappa (from a table with the categories in order, because psych puts text and factors in alphabetical order, which gives the wrong weights). Fleiss' kappa is apa7's own code, checked against irrCAC 1.4.
  - Not yet: Krippendorff's alpha, Gwet's AC1, and agreement by group.
- [x] **Propensity scores: weighted models (WeightIt) and `apa_balance()`** (done 2026-12-23): tables of `lm_weightit()`, `glm_weightit()`, `ordinal_weightit()`, `multinom_weightit()`, and `coxph_weightit()` models, and covariate balance of WeightIt and MatchIt objects from cobalt. Article "Propensity Scores" (`vignettes/articles/propensity.qmd`).
  - Coefficients come from WeightIt's `summary()`, because parameters 0.32.0 labels the *z* tests of `lm_weightit()` models as *t* and stops for `coxph_weightit()` models.
  - cobalt 5.1.0 divides by the *SD* of the second level of a factor for the ATT even when `focal` is the first level, so `balance_denominator()` names the group.
  - Not yet: balance of longitudinal weights (`weightitMSM`), of clusters, and of multiply imputed data (MatchThem); `apa_text()` of balance tables.
- [x] **Dunn's tests after Kruskal–Wallis tests** (done 2026-12-22): `apa_pairwise(test = "dunn")`, computed by apa7 (no new dependency) and checked against `PMCMRplus::kwAllPairsDunnTest()`; *z* (first group minus second), adjusted *p*, and the rank-biserial correlation of each pair; independent groups only. Shown in the "Post Hoc Comparisons" article.
- [ ] Post hoc comparisons after Cochran's *Q* (idea, 2026-12-20; needs a new dependency or own code, so wait for a request)

### 5. After CRAN

### 6. Other analyses reported by easystats

Roughly in order of how often they appear in APA-style papers. Models of other classes give a clear error (or, if they inherit a method that was not checked for them, a warning; TAB-9) until they are supported. Bayesian models wait until the rest are more or less complete.

- [ ] Other regression families via `parameters`
- [x] **Website example of marginaleffects output** (done 2026-12-22: `marginaleffects.qmd`, with average slopes, risk ratios, odds ratios, group comparisons, and an ordinal outcome)
- [x] **emmeans output in `apa_means()` and `apa_contrasts()`** (done 2026-12-22: `emmGrid` and `emm_list` objects, read by `R/emmeans.R` into the form of modelbased output; pairs, other contrasts, interaction contrasts, and combined sets; ratios and odds ratios with `type = "response"`; the adjustments of *p*-values and intervals that emmeans used, from the messages of its summary; Cohen's *d* only with `sd`, because contrasts keep neither the model nor its residual *SD*). Shown in the marginal means article.
  - Not included: `emmeans::emtrends()` (errors point to `apa_slopes()`), `emmeans::eff_size()`, `emmeans::joint_tests()`, one-sided and equivalence tests, and Bayesian models.

### Workarounds for easystats bugs

Bugs in easystats packages that apa7 works around. Each has a test in `tests/testthat/test-easystats-workarounds.R` that checks the bug still exists, so it fails once the bug is fixed (TEST-7). The tests are skipped on CRAN and run in `R-CMD-check.yaml` and, against the development versions, in `easystats-dev.yaml`. When one fails, remove the workaround, delete the test, and move the row to Done. A bug that is fixed only in a development version keeps its row and workaround; its test is skipped for development versions, so it fails when the fix reaches CRAN. Recheck when a new version comes out. Last checked 2026-12-29.

| Bug | Versions with the bug | Workaround in apa7 | Test |
|---|---|---|---|
| `parameters::model_parameters(vcov = ~cluster)` ignores the formula without a warning, so the standard errors are the ordinary ones (found 2026-12-23) | parameters 0.32.0, insight 1.8.0 | `cluster_vcov()` (R/vcov.R) asks for `sandwich::vcovCL()` with the clusters instead, or stops | "parameters still ignores a formula in vcov" |
| `parameters::equivalence_test()` adds the *p*-values of the two one-sided tests instead of taking the larger, and reverses the sign of the estimate, so *p* is wrong when the bounds are not symmetric around 0 (*p* = 1 for an "Accepted" result) (found 2026-12-24; not reported yet) | parameters 0.32.0 | `equivalence_p()` (R/equivalence.R) computes it | "parameters' equivalence test still has the wrong p-value" |
| `parameters::format_parameters()` reads a colon in a factor level (e.g., "No: other") as an interaction, and `standardise_parameters(method = "basic")` stops ("undefined columns selected") for such models (found 2026-12-23) | parameters 0.32.0, effectsize 1.0.3 | `format_model_terms()` and `basic_standardized()` (R/quantreg.R) | "easystats still misreads factor levels with colons" |
| `insight::get_variance()` calls a mixed model singular when the determinant of the covariance matrix of its random effects is below a fixed tolerance, whatever the units of the outcome, and `performance::r2()` then leaves all the random effects out of the marginal *R*^2^ (.58 instead of .28 for `sleepstudy` in seconds) (reported 2026-12-24: [easystats/performance#1138](https://github.com/easystats/performance/issues/1138)) | performance 0.20.0, insight 1.8.0 | `correct_mixed_r2()` and `mixed_r2()` (R/list_rows.R) use a tolerance of -1 | "performance still leaves random effects out of R2 when their variances are small" |
| effectsize computes the intervals of *&omega;*^2^ and *&epsilon;*^2^ from the *F* that corresponds to the bias-corrected estimate instead of the observed *F*, so they are too low ([0, 0] whenever *F* < 1) and cover small effects too rarely (83% for .05 with 80 cases) (found 2026-12-24; not reported yet) | effectsize 1.0.3 | `f_es_ci()` and `unbiased_es_ci()` (R/anova.R) convert the interval of partial *&eta;*^2^; no interval of *&omega;*^2^ in repeated-measures designs | "effectsize's intervals of omega squared still come from a reduced F" |
| `performance::r2_tjur()` ignores the weights of the model (found 2026-12-23) | performance 0.20.0 | `correct_criteria()` (R/list_rows.R) computes it with `tjur_r2()` | "performance's Tjur R2 still ignores weights" |
| `parameters::n_factors(n, correlation_matrix = r)` fails inside the function ("argument is of length zero"), though parameters' own error message asks for that call | parameters 0.30.0, 0.32.0 | `apa_n_factors()` takes only data frames and `n_factors()` output | "parameters::n_factors() still fails with a correlation matrix" |
| `modelbased::estimate_contrasts(comparison = "omnibus")` gives the wrong *df* (*F*(3, 42) for a three-level factor, where the ANOVA gives *F*(2, 42)) | modelbased 0.19.0, 0.20.0 | No joint or omnibus tests in `apa_contrasts()` and `apa_means()` (on hold, see Done for 0.3.0) | "modelbased's omnibus test still has the wrong df" |
| `parameters::model_parameters()` of `coxme` models with nested clusters (e.g., `(1 | inst/sex)` with a factor `sex`) warns "'/' not meaningful for factors": `insight::get_data()` calls `model.frame()` on the whole formula, which divides the factors | insight 1.8.0 | `muffle_coxme_nesting_warning()` (R/coxme.R) muffles that warning around the calls to `model_parameters()` | "insight's data of coxme models with nested clusters still warn" |
| `effectsize::eta_squared(generalized = TRUE)` gives two-sided intervals that exclude the estimate ([0, 0] for estimates above 0 in mixed designs) (fixed in the development version, 1.0.3.4, which gives intervals only where they equal those of partial *&eta;*^2^: [easystats/effectsize#746](https://github.com/easystats/effectsize/pull/746)) | effectsize 1.0.3 (first seen before 0.3.0) | `drop_generalized_ci()` leaves out the CI of generalized *&eta;*^2^, with a warning | "effectsize's generalized eta squared intervals can still exclude the estimate" |
| `effectsize::eta_squared(partial = FALSE)`, and the same for *&omega;*^2^ and *&epsilon;*^2^, counts the other effects as error in its intervals, so they are too wide and can include 0 when *F* is significant (reported 2026-12-22: [easystats/effectsize#770](https://github.com/easystats/effectsize/issues/770); on 2026-12-23 the maintainer proposed raising a lower bound of 0 when *F* is significant, which keeps the coverage but not a narrower interval: written in [easystats/effectsize#771](https://github.com/easystats/effectsize/pull/771), merged 2026-12-25. Decided 2026-12-26: apa7 keeps hiding these intervals, because they are still too wide, and in some repeated-measures designs they are [0, 0] for an estimate above 0) | effectsize 1.0.3 | `drop_nonpartial_ci()` (R/anova.R) leaves out the CI, with a warning, unless there is one effect and one error term | "effectsize's intervals of non-partial eta squared still count other effects as error" |
| `performance::test_likelihoodratio()` does not refit mixed models fit by REML: it evaluates the likelihood at the REML estimates (`lmer`, `lme`), or compares the REML likelihoods (`glmmTMB`), so *&chi;*^2^ differs from `anova()` (reported 2026-12-22: [easystats/performance#1134](https://github.com/easystats/performance/issues/1134)) | performance 0.20.0 | `mixed_lr_tests()` (R/list_rows.R) refits the models by maximum likelihood | "performance still tests REML models without refitting them" |
| `parameters::model_parameters()` of a `glm` with an estimated dispersion (e.g., Gamma) reports *t* and its *df* but takes *p* from the normal distribution, with its default `ci_method` (reported 2026-12-22: [easystats/parameters#1384](https://github.com/easystats/parameters/issues/1384); fixed in the development version, 0.32.0.1, 2026-12-26: [easystats/parameters#1385](https://github.com/easystats/parameters/pull/1385). When it is on CRAN, require that version in `DESCRIPTION` and remove the workaround) | parameters 0.32.0 | `glm_parameters_table()` (R/parameters.R) takes *p* from `ci_method = "residual"` | "parameters still takes p of GLMs with t statistics from the normal distribution" |
| `insight::get_loglikelihood()` is infinite or wrong for GLMs and GAMs whose outcome is computed in the formula (`cbind(k, 8 - k)`, `status == 2`, `factor(status)`, `I(k + 1)`), and so are the AIC and likelihood ratio tests of performance, and the *R*^2^ of Gaussian and inverse Gaussian GLMs (reported 2026-12-22, the outcomes other than `cbind()` in a comment: [easystats/insight#1437](https://github.com/easystats/insight/issues/1437); only `cbind()` is fixed in the development version, 1.8.0.7: [easystats/insight#1439](https://github.com/easystats/insight/pull/1439)) | insight 1.8.0 | `correct_criteria()` (R/list_rows.R) and `likelihood_ratio_tests()` (R/nesting.R) | "insight still gets the likelihood of outcomes computed in the formula wrong" |
| `parameters::model_parameters()` of `rstanarm::stan_glm.nb()` models stops with "'by' must specify a uniquely valid column", because `insight::get_priors()` gives their priors without parameter names (reported 2026-12-22: [easystats/insight#1438](https://github.com/easystats/insight/issues/1438)) | insight 1.8.0 | `bayes_stanreg_priors()` takes the priors from `rstanarm::prior_summary()`, as it does for other `rstanarm` models with flat priors, whose priors also have no parameter names | "parameters still fails for the priors of rstanarm negative binomial models" |
| `performance::model_performance()` of `brms` models with several outcomes stops with "$ operator is invalid for atomic vectors" (fixed in the development version, 0.20.0.45: [easystats/performance#1114](https://github.com/easystats/performance/pull/1114)) | performance 0.20.0 | `bayes_multivariate_fit()` | "brms models with several outcomes have an R2 for each" (in `test-brms.R`, because each `brms` model takes long to compile) |
| `parameters::model_parameters(effects = "random")` of `nlme::lme()` models leaves out correlations between slopes, and names the first random effect as the intercept in the others (reported 2026-12-31: [easystats/parameters#1389](https://github.com/easystats/parameters/issues/1389)) | parameters 0.32.0 | `lme_correlations()` (R/mixed_models.R) takes the correlations from the model | "parameters still leaves out correlations of the random slopes" |

Fixed in easystats:

- [x] `performance::test_wald()` of GLMs divided by the deviance of the largest model over its *df*, not by the dispersion that `summary()` and `anova()` use, and gave no *F* tests of quasi-binomial models (reported 2026-12-22: [easystats/performance#1135](https://github.com/easystats/performance/issues/1135); fixed in the development version 2026-12-26: [easystats/performance#1136](https://github.com/easystats/performance/pull/1136); performance 0.20.0 still has the bug). The test of the bug was removed 2026-12-26. `mean_square_change()` (R/nesting.R) stays, because it follows apa7's own rule for which models are nested (TAB-7) and tests sequences by stretches.

Not from easystats: marginaleffects 1.0.0 gives wrong standard errors when variable names are not syntactic, so `apa_slopes()`, `apa_contrasts()`, and `apa_means()` stop for its output from such models (and refit models given directly). It also tests ratios against 0 by default, so those tests are left out with a warning. The tests "marginaleffects gives wrong standard errors for non-syntactic names, so they stop" and "tests of whether ratios are 0 are not shown" (`test-marginaleffects.R`, skipped on CRAN) fail once either changes.

Not from easystats: flextable 0.10.5 writes `\fontspec{font} ` directly before text that starts with `[`, which LaTeX reads as font options, so tables with intervals fail in xelatex and lualatex. `knit_print.apaflextable()` (R/latex.R) puts `{}` before the bracket. The test "flextable still leaves brackets unprotected after \fontspec" in `test-latex.R` fails once flextable fixes it.

Not from easystats: Quarto 1.11.10 ends a cell with a table when a table in a Word document has a caption above it, so Word says that the file is corrupted ([quarto-dev/quarto-cli#10587](https://github.com/quarto-dev/quarto-cli/issues/10587); seen in 1.6.5 through 1.12.2). `end_word_table()` (R/latex.R) adds a paragraph. The test "Quarto still ends a cell with a table in Word" in `test-document-output.R` fails once Quarto fixes it. Quarto is not updated with R packages, so keep the workaround while people still use earlier versions, and limit the test to those.

### Statistics in running text

- [x] **`apa_text()`** (done 2026-12-22): one result of a finished table as APA-style markdown, from values stored in the table (RET-3); `lm` and `glm` parameters, `apa_anova()`, `apa_htest()`, `apa_means()`, `apa_contrasts()`, `apa_slopes()`, `apa_pairwise()`, `apa_performance()` (with the test of the whole model), `apa_performance_comparison()`, and `apa_cor()`. Shown in the "Statistics in Running Text" article.
  - Lists of `lm` and `glm` models in `apa_parameters()` and `apa_performance()`, and stacked `apa_htest()` tables (done 2026-12-22).
  - Mixed models (`lmer`, `glmer`, `glmmTMB`, `lme`), alone and in lists (done 2026-12-22).
  - Ordinal, multinomial, survival, and robust models (`polr`, `clm`, `multinom`, `coxph`, `clogit`, `survreg`, `rlm`, `lmrob`, `glmrob`, and rms models), alone and in lists (done 2026-12-22).
  - Survey, GEE, panel, fixed-effects, instrumental-variable, `lm_robust`, zero-inflated, and hurdle models, alone and in lists (done 2026-12-23). The text of a list's tests is that of its own test rows, which follow `vcov` (`plm`) and `se` (`gee`).
  - Pooled (`mice`), additive, quantile, beta, `gls`, Tobit, multivariate, mixed ordinal, and mixed Cox models, meta-analyses, and first-stage tables, alone and in lists (stage 3, done 2026-12-23).
  - Random effects of mixed models, alone and in lists (done 2026-12-23): the *SD*, correlation, variance, or covariance, named by cluster and term.
  - Not yet: residual correlations and variance functions of `nlme::lme()` models, and subgroup meta-analyses.
- [x] (done 2026-12-23) `apa_performance()` of a meta-regression with Knapp-Hartung tests (`metafor::rma(test = "knha")`) labels the test of the moderators *Q*~M~(3), but metafor's statistic is then *F*(3, 9) (found 2026-12-23). `apa_text()` writes it as *F*. Fix the header and the note's definition.
- [x] `apa_performance_comparison()` of one mixed model (not a list) shows only the conditional *R*^2^, without the marginal one, and puts the `Model` column last (found 2026-12-24). Fixed 2026-12-25.
- [x] `apa_performance()` of some hurdle models warns "NaNs produced" (found 2026-12-23): `performance::performance_score()` 0.20.0, which `metrics = "all"` runs; apa7 does not use the score. Ask performance for only the metrics needed, or report it. Fixed 2026-12-25.
- [x] **`vcov` and the tests of lists** (done 2026-12-23): lists of `lm`, `glm`, `ivreg`, and `fixest` models are tested with the `vcov` of their coefficients, in rows, in columns (stars), and in `apa_performance_comparison(vcov = )`. The clustered *t* tests of `fixest` models given `vcov` had the wrong *df* (parameters 0.31.0 uses the residual *df*); apa7 now gives parameters a model that has those standard errors.
- [x] **Notes that name a `vcov` that was not used** (done 2026-12-23): `coxph`, `clogit`, `multinom`, `betareg`, `tobit`, and VGAM Tobit models. The note compares the standard errors with the model's own (`used_vcov_sentence()`).
- [x] **Lists of other likelihood models given `vcov`** (done 2026-12-23): Wald tests for `polr`, `clm`, `clmm`, `survreg`, `tobit`, `gls`, `zeroinfl`, and `hurdle`. The notes of `mlm`, `lmrob`, `glmrob`, and mixed models say that their tests do not use it.
- [x] (done 2026-12-23) Notes of `lmer`, `lme`, `glmmTMB`, `rlm`, and `lmrob` tables do not say that `vcov` (e.g., a function) changed the standard errors, or name the model's own instead (found 2026-12-23).
- [x] (done 2026-12-23, with `apa_performance_comparison(se = )`) `se = "naive"` (`gee`) and `se` (`rq`) reach the test rows of lists but not `apa_performance_comparison()`, so statistics chosen with `performance_parameters = c("Chi2", "p")` or shown in columns use the default standard errors.
- [x] **Lists of models of different kinds** (done 2026-12-22): no changes in fit or tests in `apa_parameters()` and `apa_performance_comparison()`, and a note that says so (`are_comparable()`, TAB-7). Before, they had tests that meant nothing (e.g., *&chi;*^2^ = 798.53 for `coxph` then `survreg`).
- [x] (done 2026-12-23) Notes of lists that mix a robust regression with an `lm` or `glm` model repeat the *N* sentence (found 2026-12-22).
- [x] **Ordinal models with only thresholds** (`ordinal::clm(y ~ 1)`; done 2026-12-22), alone and as the first model in a list.
- [x] **Tests of partial correlations in `apa_cor()`** (done 2026-12-22): *N* - 2 - *k* degrees of freedom for the correlations tested with *t* (`partial_correlation_tests()`), because correlation 0.8.8 uses *N* - 2; checked against regression coefficients and `ppcor::pcor()`.
  - Fixed in the development version of correlation (easystats/correlation#401, merged 2026-12-02) with the same rule. apa7 keeps tests that already count the controls, so nothing needs to change when it is released. Once apa7 requires that version, remove `partial_correlation_tests()`. Partial Spearman and Kendall correlations (of residuals, with their own tests) are not corrected in either package (for Spearman, see easystats/correlation#431).

## Models supported by parameters

The 252 model classes that `parameters::model_parameters()` supports (`parameters::supported_models()`, parameters 0.30.0, listed 2026-11-29), with the 62 that apa7 supports checked (recounted 2026-12-22). A test (`test-supported-models.R`) checks this list against `apa_supported_models()`. A class is checked when an apa7 function has a method for it, or when it reaches one by inheritance (e.g., `lmerMod` through `merMod`) and tests cover it. Classes that reach an apa7 method by inheritance without tests are left unchecked with a remark. apa7 also supports classes that are not in this list: `bam` and `MASS::glm.nb` models, ANOVA tables from `stats::anova()` and `car::Anova()` (`apa_anova()`), `parameters::n_factors()` output (`apa_n_factors()`), `psych::fa()` and `psych::principal()` (`apa_loadings()`, `apa_factor_cor()`), and `correlation::correlation()` output (`apa_cor()`).

- [ ] `aareg`
- [x] `afex_aov`: `apa_anova()`, `apa_parameters()`
- [ ] `AKP`
- [x] `Anova.mlm`
- [ ] `anova.rms`
- [x] `aov`: `apa_anova()`, `apa_parameters()`
- [x] `aovlist`: `apa_anova()`, `apa_parameters()`
- [ ] `Arima`
- [ ] `asym`
- [ ] `averaging`
- [ ] `bamlss`
- [ ] `bamlss.frame`
- [ ] `bayesQR`
- [ ] `bayesx`
- [ ] `BBmm`
- [ ] `BBreg`
- [ ] `bcplm`
- [ ] `betamfx`
- [ ] `betaor`
- [x] `betareg`: `apa_parameters()`, `apa_performance()`
- [x] `BFBayesFactor`: `apa_htest()` (*t*, correlation, proportion, and contingency table tests)
- [ ] `bfsl`
- [ ] `BGGM`
- [ ] `bife`
- [ ] `bifeAPEs`
- [ ] `bigglm`
- [ ] `biglm`
- [ ] `blavaan`: Bayesian lavaan; on hold with the other Bayesian models
- [ ] `blrm`
- [ ] `bracl`
- [ ] `brglm`
- [x] `brmsfit`: `apa_parameters()`, `apa_performance()`
- [ ] `brmultinom`
- [ ] `btergm`
- [x] `censReg`: `apa_parameters()`, `apa_performance()` (cross-sectional Tobit models; panel models give an error)
- [ ] `cgam`
- [ ] `cgamm`
- [ ] `cglm`
- [x] `clm`: `apa_parameters()`, `apa_performance()`
- [ ] `clm2`
- [x] `clmm`: `apa_parameters()`, `apa_performance()` (2026-11-29)
- [ ] `clmm2`
- [x] `clogit` (done 2026-12-21: odds ratios, matched sets in the note, Cox fit statistics and likelihood ratio comparisons)
- [ ] `coeftest`
- [ ] `complmrob`
- [ ] `confusionMatrix`
- [x] `coxme`: `apa_parameters()`, `apa_performance()`, lists and `apa_performance_comparison()` (done 2026-12-21: hazard ratios, random-effect *SD*s and *r*s as for lme4, cases, events, and clusters in the note; AIC, BIC, and likelihood ratio tests from the integrated partial likelihood)
- [x] `coxph`: `apa_parameters()`, `apa_performance()`
- [x] `coxph.penal` (done 2026-12-21: frailty and ridge terms, with the frailty's variance and Wald test in the note; `pspline()` terms give an error)
- [x] `coxph_weightit` (done 2026-12-23: *z* tests from WeightIt's `summary()`, `covariates = FALSE`, Wald comparisons of models with the same weights, no fit statistics)
- [ ] `coxr`
- [ ] `cpglm`
- [ ] `cpglmm`
- [ ] `crch`
- [ ] `crq`
- [ ] `crqs`
- [ ] `crr`
- [ ] `dep.effect`
- [ ] `DirichletRegModel`
- [ ] `draws`
- [ ] `drc`
- [ ] `eglm`
- [ ] `elm`
- [x] `emmGrid`: `apa_means()`, `apa_contrasts()`
- [ ] `epi.2by2`
- [ ] `ergm`
- [x] `estimate_contrasts`: `apa_contrasts()`
- [x] `estimate_means`: `apa_means()`
- [x] `estimate_slopes`: `apa_slopes()`
- [ ] `externVar`
- [ ] `externX`
- [ ] `fdm`
- [ ] `feglm`
- [ ] `feis`
- [ ] `felm`
- [ ] `fitdistr`
- [x] `fixest`
- [ ] `flac`
- [ ] `flexsurvreg`
- [ ] `flic`
- [x] `gam`: `apa_parameters()`, `apa_performance()` (mgcv; also `bam`)
- [ ] `Gam`
- [ ] `gamlss`
- [ ] `gamm`
- [ ] `gamm4`
- [ ] `garch`
- [ ] `gbm`
- [x] `gee`: `apa_parameters()`, `apa_performance()` (done 2026-12-21: the `geeglm` table with robust or naive (`se`) standard errors and working-correlation rows without SEs; QIC computed as `geepack::QIC()` does; lists tested with Wald *&chi;*^2^ tests from the robust covariance matrix. Before, `gee` models inherited the `glm` table)
- [x] `geeglm`: GEE tables with robust SEs, working correlation rows, QIC, and Wald tests in lists
- [ ] `ggcomparisons`
- [ ] `glht`
- [ ] `glimML`
- [x] `glm`: `apa_parameters()`, `apa_performance()` (also `MASS::glm.nb`)
- [ ] `Glm`
- [x] `glm_weightit` (done 2026-12-23: *z* tests from WeightIt's `summary()`, `covariates = FALSE`, Wald comparisons of models with the same weights, no fit statistics)
- [x] `glmerMod`: through the `merMod` methods
- [ ] `glmgee`
- [ ] `glmm`
- [ ] `glmmadmb`
- [ ] `glmmPQL`: `apa_parameters()` gives an error that suggests `lme4::glmer()` or glmmTMB
- [x] `glmmTMB`: `apa_parameters()`, `apa_performance()`
- [x] `glmrob` (done 2026-12-21: method Mqle; the `glm` table with a robust note, no fit statistics, robust Wald comparisons; other methods give an error)
- [ ] `glmRob`
- [ ] `glmx`
- [x] `gls` (done 2026-12-03: coefficients, residual-structure rows and note as for `lme`, AIC/BIC, likelihood ratio tests of ML refits)
- [ ] `gmnl`
- [ ] `hglm`
- [ ] `HLfit`
- [x] `htest`: `apa_htest()`
- [x] `hurdle`: `apa_parameters()`, `apa_performance()`
- [ ] `iv_robust`
- [ ] `ivFixed`
- [ ] `ivprobit`
- [x] `ivreg`
- [ ] `joint`
- [x] `lavaan`: `apa_parameters()`, `apa_performance()`, `apa_loadings()`, `apa_factor_cor()`
- [ ] `lcmm`
- [x] `lm`: `apa_parameters()`, `apa_performance()`, `apa_anova()`
- [x] `lm_robust`: `apa_parameters()`, `apa_performance()`, lists and `apa_performance_comparison()` (done 2026-12-14)
- [x] `lme`: `apa_parameters()`, `apa_performance()`
- [x] `lmerMod`: through the `merMod` methods
- [x] `lmerModLmerTest`: through the `merMod` methods; `apa_anova()`
- [ ] `lmodel2`
- [x] `lmrob`: `apa_parameters()`, `apa_performance()`
- [ ] `lmRob`
- [x] `logistf` (done 2026-12-23: its own tests and intervals, Tjur's *R*^2^, penalized likelihood ratio comparisons; not `flic` or `flac`)
- [ ] `logitmfx`
- [ ] `logitor`
- [ ] `logitr`
- [ ] `LORgee`
- [ ] `lqm`
- [ ] `lqmm`
- [x] `lrm` (done 2026-12-21: rms; refit as a binomial `glm` or, for ordinal outcomes, `ordinal::clm()`)
- [x] `manova`
- [ ] `MANOVA`
- [x] `slopes`, `comparisons`, `predictions`, and `hypotheses` (marginaleffects): `apa_slopes()` takes `slopes` objects, `apa_contrasts()` takes `comparisons` objects (differences, ratios, and odds ratios) and tests of hypotheses, and `apa_means()` takes `predictions` objects, also for ordinal and multinomial models (2026-12-22)
- [ ] `marginaleffects.summary`
- [ ] `margins`
- [ ] `maxLik`
- [ ] `mblogit`
- [ ] `mclogit`
- [ ] `mcmc`
- [ ] `mcmc.list`
- [ ] `MCMCglmm`
- [ ] `mcp1`
- [ ] `mcp12`
- [ ] `mcp2`
- [ ] `med1way`
- [x] `mediate`: `apa_parameters()` (done 2026-12-03; `medsens` sensitivity analyses too)
- [x] `merMod`: `apa_parameters()`, `apa_performance()`, `apa_anova()`
- [ ] `merModList`
- [ ] `meta_bma`
- [ ] `meta_fixed`
- [ ] `meta_random`
- [ ] `metaplus`
- [ ] `mhurdle`
- [x] `mipo` (pooled models after multiple imputation; done 2026-12-08)
- [x] `mira` (pooled models after multiple imputation; done 2026-12-08; `lmer` and `glmer` analyses, `R/mice_mixed.R`, done 2026-12-23. Not included: glmmTMB, nlme, and ordinal mixed models, and pooled tests of random effects, which mitml's D4 method could give)
- [x] `mixed`: afex; `apa_anova()`, `apa_parameters()` (done 2026-12-14: *F* tests with Satterthwaite or Kenward-Roger df, likelihood ratio and parametric bootstrap tests, including GLMMs)
- [ ] `MixMod`
- [ ] `mixor`
- [ ] `mjoint`
- [ ] `mle`
- [ ] `mle2`
- [x] `mlm`: MANOVA tables with `apa_anova()`, coefficients by outcome with `apa_parameters()`, and fit by outcome with `apa_performance()`, and lists compared by Pillai's trace (2026-12-14)
- [ ] `mlogit`
- [ ] `mmclogit`
- [ ] `mmlogit`
- [ ] `mmrm`
- [ ] `mmrm_fit`
- [ ] `mmrm_tmb`
- [ ] `model_fit`
- [x] `multinom`: `apa_parameters()`, `apa_performance()`
- [x] `multinom_weightit` (done 2026-12-23: *z* tests from WeightIt's `summary()`, `covariates = FALSE`, Wald comparisons of models with the same weights, no fit statistics)
- [ ] `mvord`
- [ ] `negbinirr`
- [ ] `negbinmfx`
- [ ] `nestedLogit`
- [ ] `nlme`
- [x] `ols` (done 2026-12-21: rms; refit as `lm`)
- [ ] `onesampb`
- [ ] `oohbchoice`
- [x] `ordinal_weightit` (done 2026-12-23: *z* tests from WeightIt's `summary()`, `covariates = FALSE`, Wald comparisons of models with the same weights, no fit statistics)
- [x] `orm` (done 2026-12-21: rms; refit as `ordinal::clm()` with the matching link)
- [ ] `pgmm`
- [ ] `phyloglm`
- [ ] `phylolm`
- [x] `plm`: `apa_parameters()`, `apa_performance()` (done 2026-12-21: within, random, pooling, first-difference, and between models; robust standard errors with `vcov` and `vcov_args`; lists tested with Wald *F* tests from `vcov`; models with instruments give an error)
- [ ] `PMCMR`
- [ ] `poissonirr`
- [ ] `poissonmfx`
- [x] `polr`: `apa_parameters()`, `apa_performance()`
- [ ] `probitmfx`
- [x] `psm` (done 2026-12-21: rms; the table of `survreg` models)
- [ ] `Rchoice`
- [ ] `ridgelm`
- [ ] `riskRegression`
- [ ] `rjags`
- [x] `rlm`: `apa_parameters()`, `apa_performance()`
- [x] `rlmerMod` (done 2026-12-24: Satterthwaite *t* tests and robust Wald comparisons; not `vcov`)
- [ ] `RM`
- [x] `rma`: `apa_parameters()`, `apa_performance()`, `apa_subgroups()`, `apa_publication_bias()`
- [x] `rma.uni`: through the `rma` methods
- [ ] `rms`
- [ ] `robmixglm`
- [ ] `robtab`
- [x] `rq`: `apa_parameters()`, `apa_performance()`
- [x] `rqs`: `apa_parameters()`, `apa_performance()`
- [ ] `rqss`
- [ ] `rvar`
- [ ] `Sarlm`
- [ ] `scam`
- [ ] `sdmTMB`
- [ ] `selection`
- [ ] `sem`
- [ ] `SemiParBIV`
- [ ] `semLm`
- [ ] `semLme`
- [ ] `seqanova.svyglm`
- [ ] `serp`
- [ ] `slm`
- [ ] `speedglm`
- [ ] `speedlm`
- [ ] `stanfit`
- [ ] `stanmvreg`
- [x] `stanreg`: `apa_parameters()`, `apa_performance()`
- [ ] `summary.lm`
- [ ] `survfit`
- [x] `survreg`: `apa_parameters()`, `apa_performance()`
- [ ] `svy2lme`
- [ ] `svy_vglm`
- [ ] `svychisq`
- [x] `svycoxph`
- [x] `svyglm`: `apa_parameters()`, `apa_performance()`, `apa_performance_comparison()` (done 2026-12-06; also `svrepglm`)
- [x] `svyolr`
- [ ] `svysurvreg`
- [ ] `systemfit`
- [ ] `t1way`: `apa_htest(test = "t1way")` runs the test from data (2026-12-21); WRS2 objects are not accepted
- [x] `tobit`: AER; `apa_parameters()`, `apa_performance()` (done 2026-12-14, with `censReg` and `VGAM::vglm(family = tobit)`; lists of those two and panel `censReg` models give an error)
- [ ] `trimcibt`
- [ ] `truncreg`
- [ ] `vgam`
- [ ] `vglm`: only the `VGAM::tobit()` family so far; other families give an error
- [ ] `wbgee`
- [ ] `wblm`
- [ ] `wbm`
- [ ] `wmcpAKP`
- [ ] `yuen`: `apa_htest(test = "yuen")` runs the test from data (2026-12-21); WRS2 objects are not accepted
- [ ] `yuend`: `apa_htest(test = "yuen")` runs the test from data (2026-12-21); WRS2 objects are not accepted
- [ ] `zcpglm`
- [x] `zeroinfl`: `apa_parameters()`, `apa_performance()`
- [ ] `zerotrunc`

## Ideas / backlog

- [ ] **Check apa7 against easystats updates** (idea, 2026-12-20). Packages: insight, parameters, performance, effectsize, modelbased, correlation, datawizard, bayestestR.
  - [x] Add a scheduled GitHub Actions workflow (weekly, plus manual dispatch) that runs `R CMD check` and the tests with the development versions from easystats.r-universe.dev. A failing test or a changed snapshot opens an issue. (There is no R-CMD-check workflow yet, only `pkgdown.yaml` and `rhub.yaml`.) Done 2026-12-20: `.github/workflows/easystats-dev.yaml`, Mondays 06:00 UTC, with `NOT_CRAN=true` so the tests skipped on CRAN run too. It installs the CRAN dependencies, replaces the eight packages above with their r-universe builds (stopping if any is older than r-universe's), lists both versions in the run summary, and runs `R CMD check`. A failed scheduled run opens an issue, or comments on the open one. Not yet run on GitHub: start it once by hand (Actions → easystats-dev.yaml → Run workflow) after pushing. First run (2026-12-20, by hand): one failure, from effectsize 1.0.3.4, whose `cohens_w()` now corrects for small-sample bias by default ("Breaking Changes" in its development NEWS); fixed by asking for `adjust = FALSE`, as for *V* and *&phi;*. The run also showed a new `eta_squared()` warning about Type I sums of squares, only in tests that call effectsize directly.
  - [x] Add a step to "Before the next CRAN release": run the tests against the current CRAN versions of these packages, and record their version numbers there. Done 2026-12-29: all tests passed. insight 1.8.0 corrects the *R*^2^ and ICC of beta and beta-binomial mixed models, so apa7 requires it.
  - [x] Keep a list of workarounds for specific easystats versions, each with the version and the test that would show it is fixed (done 2026-12-21: "Workarounds for easystats bugs" under "easystats tables", with tests in `test-easystats-workarounds.R`; all three bugs are still in the current CRAN versions): parameters 0.30.0 correlation-matrix input (`apa_n_factors()`), modelbased 0.19.0 omnibus *df* (joint/omnibus tests on hold), effectsize generalized η² CIs (hidden). Recheck them when a new version comes out.
- [ ] **Decide whether to support rstatix output** (idea, 2026-12-20; on hold 2026-12-20 until the maintainer asks again: align apa7 with easystats first. Findings with rstatix 1.1.0: test outputs (class `rstatix_test`) keep `data` and `formula` in `attr(x, "args")` but have no effect sizes or descriptives; `apa_htest(data, formula)` gives the same *t*, *df*, and *p* for `t_test()`, plus *M*, *SD*, and *d* [CI]; `anova_test()` is covered by `apa_anova()`. apa7 has no equivalent for `kruskal_test()`, `friedman_test()`, `welch_anova_test()`, or tests after `group_by()`, and only partly for pairwise comparisons (`apa_contrasts()`). Leaning toward option (b).) List the rstatix functions that psychology papers use most (e.g., `t_test()`, `wilcox_test()`, `anova_test()`, `cor_test()`, `chisq_test()`, and the effect-size functions). For each one, note the class it returns, its columns, and whether it includes effect sizes and CIs. Compare it with what `apa_htest()` (which runs its own tests; decision 2026-11-21) and `apa_anova()` already make. Choose one option and record it with a date: (a) methods for rstatix classes (TAB-9 registration, tests, NEWS), (b) an article showing how to get the same tables with apa7, or (c) no support.
- [x] **Options for what `apa_note()` includes** (requested and done 2026-12-23): `exclude` in `apa_note()` and `note_exclude` in `apa7_defaults()` leave out the sample size, abbreviations, probability notes, methods, or citations (NOTE-8). `apa_flextable(note = TRUE)` follows the default. Possible later: standard errors as a kind of their own, which needs notes that name them together with the estimator to be reworded.

- [ ] **Reduce structural debt** (2026-12-25; the list is in `dev/ARCHITECTURE.md`, "Structural debt"). Order:
  - [x] A before-and-after harness, `dev/snapshots.R` (TEST-4), so that refactors are checked against whole tables and notes.
  - [x] Cleanup (done 2026-12-25): removed the commented-out gt `apa_style()` and moved `performance_rows()` to `R/list_rows.R`; `has_conditional_r2()` and `has_random_effects()` replace the written-out lists of mixed-model classes in `R/tables.R`. `unsupported_reasons` and the CI header's glue template turned out to be in use and stay.
  - [x] A registry of per-class decisions for lists of models, as two linked tables: `model_kinds` (an ordered list in `R/model_kinds.R`: which models match; default statistics for rows, columns, and comparisons; the comparison table's builder; the test key; the stored null test and null model) and `change_test_kinds` (one entry per test key: the function, *F* or *&chi;*^2^, and the note's wording). A list of models gets the first kind that fits *every* model, not the kind of each. Entries wrap their functions (`\(m) svy_wald_tests(m)`), because R loads files alphabetically. `test_family()` stays separate. One commit per stage, with no snapshot changes and the full suite passing:
    - [x] Stage 0 (2026-12-25): more cases in `dev/snapshots.R` (classes without one, lists of different classes, the null test of each larger model, `metrics = "all"`, `vcov`, `se`).
    - [x] Stage 1 (2026-12-25): `change_test_kinds` (`R/list_rows.R`), for `pairwise_tests()`, `test_row_definition()`, and `is_f_test()`.
    - [x] Stage 2 (2026-12-25): `model_kinds` with the defaults of rows and columns, for `list_row_defaults()` and `apa_parameters.list()`. The TAB-7 test in `test-conventions.R` reads the classes of the entries.
    - [x] Stage 3 (2026-12-25): the three chains of `apa_performance_comparison()`: the default metrics and the test (`comparison` in `model_kinds`), and the code that builds each kind's table (`table`, with the functions in `R/comparison_tables.R`).
    - [x] Stage 4 (2026-12-25): `null_test` and `null_model` in `model_kinds`, for `stored_null_test()` and `null_model()`.
  - [x] Problems that the snapshots showed (kept as they were during the stages; fixed 2026-12-25): the notes of `glmrob` and `coxme` lists in columns explain stars that the table does not have; `fixest` Poisson lists warn "Unknown or uninitialised column: `Sigma`"; a list of one `coxph` or `clogit` model warns "Can't calculate weighted residuals from model"; a list of a `survreg` and a `tobit` model in rows stops, because `survival::concordance()` does not take left-censored outcomes.
  - [x] Shared checks of every class of model (2026-12-25; TEST-8, `test-model-classes.R`). They found, and this fixed: warnings ("NaNs produced") from hurdle models; no *N* in the notes of comparisons of pooled models; and empty *R*^2^ columns in lists of pooled `glm()` models in columns.
  - [x] `apa_text()` for Bayesian models (`stanreg`, `brmsfit`; 2026-12-25), the one exception in the shared checks that was a gap and not a decision.
  - [x] Split `R/tables.R` by topic into nine files (2026-12-25; no function changed, and no `Collate` field was needed).
  - [x] Split `R/formatting.R` by topic into six files (2026-12-25). Code that runs while the package loads stays together in `R/settings.R`.
  - [x] Give note records a checked set of fields (2026-12-25; NOTE-9, `R/note_records.R`). No sentence was missing.
  - [x] Move the remaining decisions about each class into `model_kinds` (2026-12-28): which models can be compared, whether tests use `vcov`, whether the null model has a constant, and refits by maximum likelihood. What stays outside, and why, is in ARCHITECTURE.md.
  - Install the missing suggested packages first (coxme, fixest, gee, ivreg, estimatr, logistf, rms, robustlmm, censReg, VGAM, rstanarm, brms, loo, BayesFactor, WeightIt, cobalt, MatchIt, emmeans, WRS2 were missing on one machine on 2026-12-25), so the snapshots cover every class.

- [ ] **Monitor some APA journals for ideas about improving tables** (idea, 2026-12-25). Mostly journals of empirical articles. Suggested list (from general knowledge of the journals, not yet checked against recent issues), with the tables to look for:
  - *Journal of Personality and Social Psychology*: correlations with descriptives, regression, mediation and moderation, several studies in one table
  - *Journal of Educational Psychology*: multilevel models, SEM, descriptives by group
  - *Journal of Applied Psychology*: correlation matrices with reliabilities, multilevel and path models
  - *Journal of Consulting and Clinical Psychology*: sample characteristics by treatment arm, longitudinal mixed models, effect sizes
  - *Psychological Assessment*: factor loadings, model fit, measurement invariance, reliability
  - *Journal of Experimental Psychology: General*: ANOVA, mixed models, Bayesian analyses
  - *Psychological Bulletin*: meta-analysis, moderator, and publication-bias tables (reviews, not primary studies)
  - [x] Trial with 13 *JPSP* articles (2026-12-25): `dev/table-ideas.md`, with its limits (mostly author manuscripts, few experiments, text only) and the ideas not listed here.
  - [x] Trial with 11 *Psychological Assessment* articles (2026-12-25): same file, with counts across both journals. Few of the journal's articles on measurement invariance could be read, so a few read by hand would help.
  - [x] Trial with 9 *Journal of Applied Psychology* articles (2026-12-25): same file. Europe PMC had only 12 of its articles since 2015, so this journal mostly needs reading by hand.
  - [x] Trial with 15 *Journal of Educational Psychology* articles (2026-12-25): same file, with counts across the four journals (48 articles). None of its 2026 articles could be read.
  - [x] Second trial with the *Journal of Applied Psychology*, 21 recent articles from PDFs supplied by the maintainer (2026-12-25): same file, with counts across all five trials (69 articles). Several outcomes side by side (22 of 69) and an estimate with its *SE* in one cell (17 of 69) were the most common ideas. PDFs of recent articles were a better source than the free full texts.
  - [x] Second trial with *JPSP*, 38 articles of 2026 from PDFs supplied by the maintainer (2026-12-28): same file, with counts across all six trials (107 articles). All are from the section Attitudes and Social Cognition, mostly experiments. Several studies in one table (13 of 38) was the most common idea. Most ideas of the earlier trials are now covered.
- [x] **Bugs found while looking for hidden test errors** (2026-12-25):
  - [x] Lists of mixed models (`lmer`, `glmer`) that are not nested get a likelihood ratio test if their numbers of parameters differ (e.g., `mpg ~ wt + hp` and then `mpg ~ qsec`, each with `(1 | carb)`), as in `lme4`'s `anova()`. The test means nothing. Leave it out, and let the note say why (`not_nested_sentence()`). Check `lme`, `glmmTMB`, and `rma` lists too (`rma` warns, but shows the test).
  - [x] `apa_parameters()` stops for `lm`, `glm`, `glm.nb`, and `ivreg` models with a redundant predictor (e.g., `wt` and `I(2 * wt)`): "`Parameter` must be size 3 or 1, not 4". `clm` and `tobit` models stop in `parameters`.
  - [x] Lists of models that are not nested stop with an error for `lm`, `glm`, `polr`, `clm`, `clmm`, `coxph`, `survreg`, `multinom`, `tobit`, `betareg`, `glmmTMB`, `glm.nb`, zero-inflated, `lmrob`, and `glmrob` models, but other classes show the models without that test. Show them, with the sentence of the note.
  - [x] Lists that start with a `betareg` model with only a constant stop: "Column `R2` doesn't exist". All four fixed 2026-12-25 (`nested_with_previous()`, `test_nested_stretches()`), and the first also for `coxme` and pooled (`mice`) models.
- [x] **Models with only a constant that stop** (found 2026-12-25): `apa_parameters()` gives an error for `coxph`, `ivreg`, and `weightit` models with only a constant, so lists cannot start with one. Fixed 2026-12-26. Not done: lists that start with a `clogit` model without predictors (performance cannot read it; alone, it works).
- [x] **A `gls` model whose data cannot be found again** (found 2026-12-25, done 2026-12-28; e.g., fit in a function, with data named `data`): the test of the first model is left out with the warning "cannot coerce class 'function' to a data.frame". The data are now found where the model was fit; if they no longer exist, the message says so.
- [x] **Lists of models with different outcomes** (from the *JPSP* trial, 2026-12-25; 12 of 48 articles in the four trials had the same predictors for several outcomes side by side). `apa_parameters()` stops for lists of `lm` and `glm` models with different outcomes ("The models' dependent variables don't have the same data"), and so does `apa_performance_comparison()` (tried with `lm`). `performance_parameters = NA` avoids it in `apa_parameters()` but drops the fit statistics. Leave out the changes and tests, say so in the note, and keep each model's own fit, as for lists of different kinds of models (TAB-7). The same error stops lists of `lm` or `glm` models of different groups (e.g., one model for men and one for women; 3 of 48 articles). A second layout: outcomes under headings (5 of the 15 *Journal of Educational Psychology* articles). For lavaan path models (4 of the 12), a layout with predictors in rows and outcomes in columns; now each path is a row. First part done 2026-12-25: lists of models with different outcomes or samples have each model's fit, no changes or tests, and a note that says so (`different_data()`, TAB-7). Second part done 2026-12-25: models side by side with `models = "columns"`. Third part done 2026-12-27: several models of each outcome (a list of lists), under spanners or headings. Last part done 2026-12-28: lavaan path models with predictors in rows and outcomes in columns (`outcomes = "columns"`), for models of one group.
- [x] **Lists of nested models that lost cases to missing values** (found 2026-12-25): lists of `lm`, `glm`, and other models stop with performance's error ("don't have the same data"), but `lmer`, `lme`, `gls`, `gam`, `rq`, and Wald-tested models are compared without a warning. The likelihood ratio tests are not valid. Give one clear error or warning for all of them, with the advice to fit the models to the same cases. Fixed 2026-12-25: no changes or tests, a warning, and a note (`warn_different_cases()`, TAB-7).
- [x] **Split the regression article into two or more** (from the maintainer, 2026-12-25; it had about 1,090 lines). Done 2026-12-25: `regression.qmd` (linear regression, equivalence tests, collinearity, table notes, printing), `regression-outcomes.qmd` (logistic, multinomial, count, beta, survival, tobit), and `regression-other.qmd` (additive, robust, quantile, Bayesian, survey-weighted, multiple imputation, instrumental variables, fixed effects).
- [x] **Reorganize the order of the articles** (from the maintainer, 2026-12-26). Done 2026-12-26: six groups in the `articles:` section of `_pkgdown.yml` (DOC-7).
- [x] **Correlations between two sets of variables in `apa_cor()`** (from the *JPSP* trial, 2026-12-25; 6 of 69 articles in the five trials): one set in rows and the other in columns, with an option for confidence intervals. Done 2026-12-26 (`columns`, `show_ci`, and output of `correlation::correlation(x, y)`).
- [x] **Reliabilities on the diagonal of `apa_cor()`** (from the *Journal of Applied Psychology* trial, 2026-12-25; 11 of the 30 articles in its two trials, 1 *JPSP* article, and none in the other two journals): an argument with the reliabilities, named by variable (e.g., from `apa_reliability()`), and a note that says what the diagonal shows. Usually in parentheses, with a dash for variables without one. Done 2026-12-25 (`reliability` and `reliability_coefficient`).
- [ ] **Correlations for clustered data** (from the journal trials, 2026-12-25; 10 of 69 articles used both triangles of a correlation matrix, and 11 had within- and between-person or group statistics): within-group correlations in one triangle and between-group correlations in the other, with *M*, both *SD*s, and the ICC. An option of `apa_cor()` for the upper triangle would also serve two samples in one matrix. First part done 2026-12-26: two samples, or two kinds of correlations, in one matrix (a named list of two). Second part done 2026-12-26: `by`, with correlations of the group means. Left: model-based correlations between groups (corrected for sampling error in the means), for small groups.
- [x] **A layout of `apa_descriptives()` with one column per statistic** (from the journal trials, 2026-12-25; 13 of 69 articles, from all four journals, and 7 of the 15 in the *Journal of Educational Psychology*): *M*, *SD*, range, and others (e.g., skewness, reliability) in their own columns, with a spanner for each group. Done 2026-12-25 (`summary_functions`, `reliability`).
- [x] **Estimate and *SE* in one cell in `apa_parameters()`** (from the journal trials, 2026-12-25; 9 of 48 articles, 6 of them in the *Journal of Educational Psychology*): e.g., 0.06 (0.01), to make room for several models or outcomes. Done 2026-12-25 (`"Coefficient_SE"` in `predictor_parameters`). Not done: an estimate with its CI in one cell.
- [x] **Several sequences of models in `apa_performance_comparison()`** (from the journal trials, 2026-12-25; 10 of 69 articles, from all four journals): a heading for each sequence, and a choice of the model to compare with. Done 2026-12-25 (a list of lists of models, and `compare_with`). Not done: sequences of latent profile models (3 of the 10 articles), which apa7 has no tables for.
- [x] **Predictors under headings in `apa_parameters()`** (from the second *Journal of Applied Psychology* trial, 2026-12-25; 5 of its 21 articles, not counted in the others): an argument with named groups of predictors, e.g., controls, Level 1, and Level 2. Done 2026-12-27 (`predictor_headings`, for every class whose rows can be matched to coefficients, and lists of models).
- [x] **Groups that differ marked in `apa_means()`** (from the same trial; 3 of its 21 articles): superscript letters, or a column such as 2 > 1, instead of a table of pairs. Done 2026-12-28 with letters (`letters` and `p_adjust`), for models only. Not done: letters for emmeans, marginaleffects, and modelbased output, for the categories of ordinal and multinomial models, or in `apa_descriptives()`; and the column.
- [x] **Multiple-group lavaan models in `apa_loadings()`** (done 2026-12-28; from the *Psychological Assessment* trial, 2026-12-25; 1 article, but its three tables were all of this kind, and 9 of the 55 titles found were about measurement invariance): loadings of each group side by side, with items under a heading for each factor. Not done: `variance = TRUE`, and `apa_factor_cor()` for several groups (both give an error that says what to use instead).
- [x] **Problems found in the *JPSP* trial** (2026-12-25):
  - [x] `apa_cor(summary_functions = "Range")` stops ("must be size 1, not 2"), although the help lists `Range`. Fixed 2026-12-25.
  - [x] `apa_performance()` of a list of meta-analyses with different numbers of studies makes a *Q* column for each *df*, and puts the second after *I*^2^. Fixed 2026-12-25.
  - [x] The note of `apa_parameters()` for such a list defines *&chi;*^2^ and stars that the table does not have, and gives the number of studies of only one meta-analysis. Fixed 2026-12-25.
- [x] **`choose_options()`, like ggdiagram's function of the same name** (from the maintainer, 2026-12-28): asks about each setting in the console (what it sets, its value now, and the choices), shows the effect of each change on a sample table, and at the end gives the code that sets what was chosen, without changing any files. In ggdiagram it sets `options()`; here it would set `apa7_defaults()`. To decide: the settings to ask about (e.g., font, size, line spacing, decimals, leading zeros, widths, citations, and what notes leave out, but probably not `column_formats` or `number_formatter`), how to show the sample table (e.g., in the viewer), and whether to add a list of the settings, their defaults, and which have changed (ggdiagram's `diagram_settings()`). Done 2026-12-28 (`R/choose_options.R`): nine settings, a sample regression table in the viewer, and `apa7_settings()`.

- [x] **Let `str_wrap_equal()` break lines at any character, not just spaces** (from the maintainer, 2026-12-28). Done 2026-12-28: `break_after` names the characters (also in `hanging_indent()`), which stay at the end of the line and must be between words of at least two letters. The default is slashes and dashes, but not hyphens, because the most equal lines would split compounds where a space would do.

- [x] **Check that the installed apaquarto version is current** (from the maintainer; done 2026-12-28 as `check_apaquarto()`, which the user runs and which only reports): compare the version in a project's `_extensions/wjschne/apaquarto/_extension.yml` with the latest one on GitHub, and say how to update when it is behind. To decide: where the check runs (e.g., in `install_apaquarto()` and `make_apaquarto()`, or a function of its own). It should pass quietly without an internet connection or an installed extension, and not run each time a document is rendered.

- [x] **Warn about unknown arguments and columns** (found and done 2026-12-28, while writing the guide for AI assistants; an argument that exists but does nothing for a kind of model still gives no warning): `apa_parameters(fit, stars = TRUE)`, `apa_htest(d, y ~ g, effectsize = "g")`, and an unknown name in `predictor_parameters` were ignored without a word, so a table could lack what was asked for.

- [x] **Bug hunt before the release** (2026-12-28): about 270 cases with messy data and combined options. Ten problems found and fixed the same day; the worst was that `apa_htest()` and `apa_pairwise()` ignored functions in their formulas (`R/formula_columns.R`).
- [x] **Second bug hunt: Bayesian and pooled models, and `choose_options()`** (2026-12-28): about 220 cases. The 248 numbers that were recomputed all agreed. Eleven problems found and fixed the same day; the worst were that `vcov` was ignored without a word, and that notes of `brms` models with several outcomes called the priors of the intercepts flat.
- [x] **Third bug hunt: Bayes factor tables, and the sample table of `choose_options()`** (2026-12-28): about 120 cases. The 164 numbers that were recomputed all agreed. Nine problems found and fixed; the worst were a note that stated the opposite one-sided hypothesis, and `apa7_defaults()` failing after a saved `number_formatter` was restored.
- [x] **Back-transformed contrasts and slopes are labeled as differences** (found 2026-12-28): with `transform = TRUE` and a log outcome, the values were ratios, but `apa_contrasts()` and `apa_slopes()` called them differences and slopes, and *d* was computed from the ratios (also in 0.4.0). Done 2026-12-28: ratios, without *d*, and an error for transformations such as `sqrt()`.

- [x] **Groups with one row lose their heading in `apa_flextable()`** (fixed 2026-12-29: they have one, unless the name is `""`; found 2026-12-28 in the second *JPSP* trial): with `row_title_column`, a group of one row gets no heading row, and its name is not in the table. The code does this on purpose (`column_n > 2`), but the help page does not say so. Show the heading, or say so in a warning.
- [x] **Estimate with its CI in one cell in `apa_parameters()`** (built 2026-12-29; from the second *JPSP* trial, 2026-12-28; 5 of its 38 articles): `"Coefficient_CI"` in `predictor_parameters`, e.g., 0.82 [0.57, 1.07], like `"Coefficient_SE"`. Probably the smallest of these four ideas.
- [x] **Raw estimates beside standardized *SE*s in `lavaan` tables** (found and fixed 2026-12-29 with a warning, unless the standardized estimates are shown too): `apa_parameters(fit, predictor_parameters = c("Coefficient", "SE"))` with `standardize = TRUE` shows raw estimates with the *SE*s, intervals, and tests of the standardized ones, and the note says that the estimates are standardized. The default columns are right.
- [x] **Several studies in one table** (from the same trial; 13 of its 38 articles): `apa_htest()` with a list of data frames or a grouping column (a row or heading per study), and `apa_cor()` with three or more samples under headings. Works now: demographics by study in `apa_descriptives()`, and models by study in `apa_parameters()`. Done 2026-12-29: both take a named list of data frames (TAB-10).
- [x] **Contrasts of several outcomes in `apa_contrasts()`** (from the same trial; 10 of 107 articles in the six trials had one row per model or outcome): a list of models, with a row or heading per outcome, and an option for contrasts in columns. Done 2026-12-29: a list of models, with `contrasts = "columns"` for contrasts side by side. Lists in `apa_means()` and `apa_slopes()`, with `outcomes = "columns"` for outcomes side by side, done 2026-12-31. Not done: contrasts side by side with `by`, and means with groups in columns and a row for each outcome.
- [x] **Trial manuscript in apaquarto** (2026-12-29): a paper with 11 tables from `psych::sat.act` and `psych::bfi`, rendered to .docx, .pdf, and .html, and read page by page. Numbers, table numbers, cross-references, notes, and references were right. Fixed the same day: crowded tables broke numbers over two lines in Word (TAB-11) and ran past the right margin in .pdf, `apa_text()` did not read `apa_chisq()` tables and gave *B* for tables of odds ratios, and notes of `apa_cor()` and `apa_loadings()` had no *N*. What apaquarto can fix (page numbers of landscape pages in .docx, a table's title left behind in .pdf) is in its own priorities.
- [x] **Problems found in the second trial manuscript** (fixed 2026-12-30): slow Kenward-Roger with thousands of rows, tables split over pages in Word, tiny superscripts in Typst, no definition of the marginal *R*^2^ in comparisons, 12-point tables in journal mode, lines broken within "(*n* = 23)" and after an interval's bracket, and the hat of *R̂* in LaTeX.
- [ ] **Problems found in the third and fourth trial manuscripts** (2026-12-30; scale development, and a matched treatment study, written from the documentation alone; each was reproduced unless noted):
  - Wrong or untrue (fixed 2026-12-30):
    - [x] The Johnson-Neyman intervals in the note of `apa_slopes()` ignore `vcov`, so they can contradict the table.
    - [x] `vcov = list(...)` in `apa_parameters()` gives ordinary standard errors, and the note says they are from a user-supplied matrix. Give an error, or a `vcov` for each model of a list.
    - [x] The notes of `apa_means()`, `apa_contrasts()`, and `apa_slopes()` do not say that standard errors are robust when `vcov` is given (`apa_parameters()` does).
    - [x] The note of `apa_balance()` leaves out the caliper, and says ATT without saying that treated cases were left unmatched.
    - [x] The note of `apa_reliability(flag = )` explains bold values when none are bold.
    - [x] After an oblique rotation, `apa_loadings(variance = TRUE)` shows psych's sums (which allow for the factor correlations), not the sums of the squared loadings shown, as the label and `factor-analysis.qmd` say. The note calls the cumulative proportion approximate, though the last one is the mean communality.
  - Layout (fixed 2026-12-30):
    - [x] One very small limit (e.g., 7.26 x 10^-4^) puts a wide gap in every other interval of its column.
    - [x] A long row label narrows the columns of stars in `apa_cor()`, so *** takes two lines in Word.
    - [x] Headings over several columns get no width of their own: words are split in Word and .pdf, and overlap in Typst.
    - [x] An underscore in a variable name gives `apa_cor()` a second, empty header row.
    - [x] A correlation table with two sets of variables overprints in one column of the journal layout (seen in the full paper only).
    - [x] In .pdf and Typst, a heading row can be the last row on a page (Word keeps it with the next row).
    - [x] Wrapped row labels lose their indent, and headings wrap in a narrow first column although the rest of the row is empty.
    - [x] Numbers in the Johnson-Neyman sentence keep the spaces that align them in columns.
    - [x] `apa_flextable()` centers columns of text after the first.
    - [x] In .pdf, the rows of a table with `font_size = 9` stay nearly as tall as at 12 points (seen in the full paper only; cause not known).
  - Messages and options:
    - [x] `apa7_defaults(ci = .99)` gives an error about `citations` (partial matching). Perhaps add a default confidence level.
    - [x] The significance level of the letters in `apa_means()` is always .05. (`letters_alpha`)
    - [x] `apa_balance()` always names the groups Treated and Control. (Only for MatchIt; now the factor's levels, or `group_names`)
    - [x] `apa_clusters(cluster_names = )` names clusters by their arbitrary numbers, so names can change places when the data change. (`order_by`)
    - [x] `apa_htest()` gives no *N*.
    - [x] No confidence interval of the standardized coefficient in `apa_parameters()`; no `apa_text()` for reliability, loadings, and model fit; the kind of kurtosis is not documented.
- [x] **Report to flextable**: four reports posted 2026-12-31. (1) Text that starts with `[` disappears from PDFs with `\fontspec` (like flextable#330, about `\setmainfont`): [flextable#741](https://github.com/davidgohel/flextable/issues/741). (2) Superscripts and subscripts are made smaller twice in Typst (39% of the text's size), and are measured at half the size of the text although Word draws them at about 65%: [flextable#742](https://github.com/davidgohel/flextable/issues/742). (3) `valign()` does not check its argument, so `valign = "middle"` stops PDFs: [flextable#743](https://github.com/davidgohel/flextable/issues/743). (4) `opts_word = list(keep_with_next = TRUE)` does nothing in `save_as_docx()`; `keep_with_next()` works: [flextable#744](https://github.com/davidgohel/flextable/issues/744). All four are also in the development version 0.10.6.068 (run 2026-12-31). Once apa7 requires flextable 0.10.6, remove `end_latex_backslashes()` and the lower lines in `typst_line_height()`. Not reported: backslashes in LaTeX are fixed in the development version (0.10.6), and links in Quarto's Word documents are a known limit (flextable#659), for which flextable has `repair_docx()` and `as_qmd()`.
- [x] **Check of every article in Word** (2026-12-31; all 23 rendered as ordinary Quarto and as apaquarto documents). Fixed: stars that wrapped in correlation tables, links that corrupted the file, notes divided between pages, and numbers at the left of tables without labels.
- [x] **Narrower columns set after `apa_flextable()`** (from the same check; fixed 2026-12-31): the padding that centers numbers is computed again when the table is printed (`recenter_padded_columns()`).
- [x] **Check of every article in PDF and Typst** (2026-12-31; ordinary Quarto and apaquarto). Fixed: tables split though they fit on a page, notes alone on the next page, headings marked on the wrong rows in PDF tables with notes, notes that touched the line above them in Typst, tables wider than the text, and a warning for tall tables with captions in Typst. Not fixed: apaquarto's PDF format still splits tables that fit on a page, because it sets the title before the table begins and asks for only three lines below it (`\apatablekeepend`); this needs a change in apaquarto, which could measure the table or read its number of rows.
- [x] **Two variables in `by` of `apa_descriptives()`** (done 2026-12-30; from the same trial; 4 of its 38 articles): *M* (*SD*) in the cells of a factorial design, with a spanner for each level of the first variable.
- [x] **Captioned tables in Word documents made with Quarto 1.11.10** (found and worked around 2026-12-30): Word said that the file was corrupted, because Quarto puts the table in a cell of another table without a paragraph after it. `end_word_table()` (R/latex.R) adds one, also for tables in divs and layouts. A test in `test-document-output.R` fails once Quarto fixes it (TEST-7).
- [x] **Report the same problem to Quarto** (not needed): it was reported in 2024, [quarto-dev/quarto-cli#10587](https://github.com/quarto-dev/quarto-cli/issues/10587), and a developer confirmed the cause on 2026-11-16. It is planned for Quarto 1.12. Tables made with flextable or gt alone are affected until then, unless their captions are below them (`tbl-cap-location: bottom`).
- [ ] **Report to marginaleffects** (found 2026-12-30; no report found): after formula.tools is loaded (logistf loads it), `hypotheses(ratio ~ pairwise)` tests ratios against 0 instead of 1, without a message (1.0.0). `add_hypothesis()` compares `as.character(hypothesis)[2]` with "ratio", and formula.tools changes `as.character()` of formulas. apa7 notices, and leaves out the tests.
- [ ] **Example of a table of text in an article** (from the same trial): at least 25 of its 38 articles have a table of limitations. `apa_flextable()` can make one from a data frame.
- [x] **Use apa7 in the maintainer's Quant II tutorials** (done 2026-12-30): eight tutorials end in apa7 tables. What was awkward is fixed: slopes of curves, invalid lavaan tests, indirect effects alone (`component`), adding a sentence to an automatic note (`add_note`), and scientific notation in intervals of odds ratios.

- [ ] **Instructions for users on how to help make apa7 better through GitHub** (maintainer's idea, 2026-12-31): evaluate whether to include them, and where (e.g., the README, an article, or the website's menu). They could cover reporting a wrong or odd table, asking for a feature or a kind of model, and fixing help pages. `.github/CONTRIBUTING.md` exists, but it is the general tidyverse text, written for programmers, and the README does not mention it. Issue forms could ask for what a report needs (the code, the versions, and a warning not to post private data).

- [x] **Wrapped lines were counted where there are none** (found and fixed 2026-12-31): `needed_widths()` counted the padding that centers numbers, which flextable also measures a third too wide, so `table_lines()` took columns of numbers for too narrow. A 13-row table of slopes got 9 wrapped lines that it does not have, so Typst warned that it was taller than a page, and it was not. PDF tables could also move to the next page too early.
- [x] **Open issues on GitHub** (fixed 2026-12-31): [#3](https://github.com/wjschne/apa7/issues/3), correlations of random slopes of `nlme::lme()` models were missing or mislabeled, and [#4](https://github.com/wjschne/apa7/issues/4), `lm()` beside a mixed model had its predictors in separate rows with `models = "columns"`. Both are closed.

- [x] **A misleading warning in `apa_htest()` and `apa_pairwise()`** (found and fixed 2026-12-31): if the second group has only two different values of the outcome, effectsize warns that "'y' is numeric but has only 2 unique values" and suggests a factor, which does not apply. The results were right. `htest_es()` does not show it.

<!-- New ideas go here until they get a priority -->

## Done

<!-- Move finished items here at release time -->

### 0.4.0 (on CRAN, 2026-12-21)

#### Release checks

- [x] Release checks for 0.4.0 (2026-12-20 and 2026-12-21): CONVENTIONS open inconsistencies 29–33 decided and fixed, full `devtools::test()`, spelling, `urlchecker::url_check()`, all articles rendered, local `R CMD check --as-cran`, GitHub Actions, win-builder, and R-hub clean. CRAN's first incoming check noted an 11-minute check time on Windows; tests over about a second now skip on CRAN (TEST-6), and the resubmission was accepted on 2026-12-21.

#### easystats tables: 2. htest objects

- [x] Stack different kinds of tests in one table (done 2026-12-03: a list of formulas named by test, or `htest` objects of different kinds; one row per test with shared columns, recorded as TAB-8)
- [x] **Kruskal–Wallis, Friedman, and Welch's ANOVA in `apa_htest()`** (idea, 2026-12-20; done 2026-12-20: `test = "oneway"` (Welch's unless `var_equal = TRUE`; effect sizes `"eta_squared"`, `"omega_squared"`, `"epsilon_squared"` from *F*), `"kruskal"` (`"rank_epsilon_squared"`, `"rank_eta_squared"`), and `"friedman"` (`y ~ condition | id`, long data, incomplete blocks dropped; `"kendalls_w"`); `htest` objects of all three (effect size for `oneway.test()` only); stacking, with both *df* of *F*; a "Comparing Several Groups" section in htest.qmd. Rank effect sizes fall back to no interval when effectsize 1.0.3's bootstrap fails, e.g., *W* = 1. No citations in the notes, as for the Wilcoxon tests). New `test` kinds (names to decide, e.g., `"kruskal"`, `"friedman"`, `"welch_anova"`), run as the other kinds are (decision 2026-11-21): the test from stats (`kruskal.test()`, `friedman.test()`, `oneway.test()`), and the effect size from the data with effectsize, because `effectsize::effectsize()` cannot find the data of these `htest` objects (checked 2026-12-20, effectsize 1.0.3).
  - Effect sizes with CIs: rank *&epsilon;*^2^ (`rank_epsilon_squared()`, or rank *&eta;*^2^) for Kruskal–Wallis, Kendall's *W* (`kendalls_w()`) for Friedman, and *&eta;*^2^ for Welch's ANOVA (approximate when variances are unequal; check `F_to_eta2()` and what to call it, or whether *&omega;*^2^ is better).
  - Columns as for the other kinds: descriptive statistics by group (median and IQR, or *M* and *SD*), *&chi;*^2^ or *F* with its *df*, *p*, and the effect size [CI]; one row per outcome; stacking with other kinds (TAB-8); `htest` objects of these kinds as input; note sentences with citations (DOC-5); NEWS under "New table functions" or "Other improvements".
  - Friedman needs repeated measures: decide the formula (e.g., `y ~ condition | id` as in `friedman.test()`, or wide columns in `Pair()`-like syntax).
  - Development effectsize (1.0.3.4) computes the CIs of `kendalls_w()`, `rank_epsilon_squared()`, and `rank_eta_squared()` from noncentral distributions and deprecates `iterations`: do not pass `iterations`, and run the easystats-dev workflow before release.
- [x] **McNemar's and Fisher's exact tests in `apa_htest()`** (idea, 2026-12-20; done 2026-12-20: `test = "fisher"` (`y ~ group`; *N*, *p*, Cramér's *V*, `"phi"`, or `"oddsratio"` for 2 × 2 tables from `effectsize::oddsratio()`; workspace 2e7 for larger tables, as in `apa_chisq()`) and `test = "mcnemar"` (`Pair(before, after) ~ 1`; categories of the two variables combined so the table is square; *N* of pairs, *&chi;*^2^, *df*, *p*, Cohen's *g* from `effectsize::cohens_g()`; Edwards's continuity correction named in the note); `htest` objects of both (no effect size); stacking; article sections in htest.qmd)

#### easystats tables: 5. After CRAN

- [x] Reorder each file in `R/` for CODE-4 (CONVENTIONS open inconsistency 19): exported functions first, split sections merged, one file per commit that changes nothing else. Keep aliases (e.g., `apa_parameters.hurdle`) and `the`/`column_format` in `R/formatting.R` below what they use, check that `devtools::document()` leaves `man/` unchanged, and list the commits in `.git-blame-ignore-revs`. Done 2026-12-02 (9cb473a). Recheck 2026-12-06: code added since then had four departures (`R/bayesian.R`, `R/mediation.R`, `R/tables.R`'s `performance_table()`, and `R/unsupported.R`'s default methods), moved in one commit per file.

#### easystats tables: 6. Other analyses reported by easystats

- [x] Multinomial logistic regression (`nnet::multinom`): one block of coefficients per outcome category, with McFadden's *R*^2^ and likelihood ratio tests for comparisons
- [x] Multivariate regression coefficients (`mlm`, from `lm(cbind(y1, y2) ~ x)`), the follow-up to the MANOVA tables of `apa_anova()` (done 2026-11-29; the plan is kept for reference). Differences from the plan: *&beta;* is computed in apa7 as `standardise_parameters(method = "basic")` does for each outcome's `lm()`, because parameters refuses to post-hoc standardize multivariate models (and `"refit"` would not standardize dummy codes, unlike the `lm` tables); NEWS lists it under bug fixes, since both functions gave wrong or no output before. Plan (2026-11-29):
  - Why now: `apa_parameters(mlm_fit)` gives an internal dplyr error (`Parameter` must be size 12 or 1, not 4), because `apa_parameters.lm()` formats one name per coefficient but `model_parameters()` returns one row per coefficient per outcome. Lists of `mlm` models fail the same way. `apa_performance(mlm_fit)` gives only *&sigma;*~*e*~, a single number for a model with several outcomes, because `performance::r2()` fails for `mlm` (colMeans error) and `model_performance()` returns only RMSE and Sigma.
  - Checked (2026-11-29, `carData::Baumann`, `cbind(post.test.1, post.test.2, post.test.3) ~ group + pretest.1`): `parameters::model_parameters()` returns 12 rows (4 coefficients &times; 3 outcomes) with a `Response` column, *t* tests with the residual df (62), and the same estimates as each outcome's own `lm()`. `standardize = "refit"` works and gives standardized coefficients per outcome (check that they match each outcome's own `lm()`). `summary(fit)` is a list of `summary.lm` objects, one per outcome ("Response post.test.1", ...), with *R*^2^ (.51, .24, .12), adjusted *R*^2^, and the overall *F* (21.67, 6.53, 2.94 on 3 and 62 df).
    1. `apa_parameters.mlm()`: the `lm` layout (*B*, *SE*, *&beta;*, *t*(*df*), *p*) with one block per outcome. Argument `outcomes = c("rows", "columns")`: `"rows"` (default) puts each block under a heading row named for the outcome, as `apa_parameters.multinom()` does (reuse its code: names formatted before the headings, then an identity formatter); `"columns"` puts the outcomes side by side under column spanners, as `quantiles = "columns"` does for `rqs` models (better for two or three outcomes with few columns). Use `pretty_parameter_names()` for names with spaces. Must not be caught by `apa_parameters.lm()` (`mlm` comes first in the class vector, so a method is enough), and `apa_parameters.manova` keeps giving the MANOVA table (it dispatches to the `aov` method first).
    2. Note: "Coefficients are from separate regressions of A, B, and C on the same predictors (*N* = 66); their tests do not account for the correlations among the outcomes. Multivariate tests of each predictor are in [the MANOVA table]." (the last sentence only as guidance in the docs, not in the note). Give *N* and the usual abbreviations and stars.
    3. `apa_performance.mlm()`: a row per outcome (an "Outcome" column) with *R*^2^, adjusted *R*^2^, *F*(*df*~1~, *df*~2~), *p*, and *&sigma;*~*e*~, computed from `summary(fit)` (not `performance`, which fails). Default metrics `c("R2", "R2_adjusted", "Sigma")`; `"all"` adds the overall *F* test. NEWS bug fix: `apa_performance()` of `mlm` models gave one *&sigma;*~*e*~ for all outcomes.
    4. Lists of `mlm` models and `apa_performance_comparison()`: a clear `cli::cli_abort()` for now (pointing to `apa_anova()` for multivariate tests), through `stop_unsupported()`-style code (done 2026-12-14: lists now get the approximate *F* of Pillai's trace from `anova(m1, m2)` as their test row, *V* in comparisons and the columns layout, and no fit rows; lists that mix `mlm` and other models give an error), not the dplyr error. Later: a test row from `anova(m1, m2)` for `mlm` models (Pillai's trace with its approximate *F*), which would need a TAB-7 entry in `list_row_defaults()`.
    5. Tests (`test-mlm.R`): coefficients against each outcome's own `lm()`, *&beta;* against `lm()` of standardized data, both layouts, headings named by the formatter, names with spaces, *N* in the note, performance rows against `summary(fit)`, lists giving the cli error, `manova` still giving the MANOVA table, and a matrix response (`lm(Y ~ x)`) with column names.
    6. Article: a "Multivariate regression" passage in the MANOVA section of `anova.qmd` (coefficients of `fit_mancova` after its MANOVA table, and `apa_performance(fit_mancova)`), with a sentence in `regression.qmd` linking to it. NEWS under "New models" (and the bug fixes); checklist row for `mlm` in this file.
    7. Not included: seemingly unrelated regressions (`systemfit`), multivariate GLMs, and multivariate mixed models.
  - Effort: about half a day.
- [x] Zero-inflated and hurdle count models outside mixed models (`pscl::zeroinfl`, `pscl::hurdle`): count and zero models under headings, only the count model exponentiated, LR tests for comparisons
- [x] Cox proportional hazards models (`survival::coxph`): hazard ratios, *N* and events in the note, Nagelkerke's *R*^2^ and concordance, likelihood ratio comparisons (2026-11-28)
- [x] Parametric survival models (`survival::survreg`): time ratios, Log(scale) row (tested for Weibull models), distribution, *N*, and events in the note, Nagelkerke's *R*^2^ and concordance, likelihood ratio comparisons (2026-11-29)
- [x] Quantile regression (`quantreg::rq`): single and several quantiles (spanners or rows), `se` argument, Koenker–Machado *R*^1^, lists compared by *R*^1^ and *AIC* (2026-11-28)
- [x] Robust regression (`MASS::rlm`, `robustbase::lmrob`) (done 2026-11-29; the plan is kept for reference). Differences from the plan: the robust scale is a new `Sigma_robust` column (*s*~robust~), because performance's `Sigma` for `rlm` is the ordinary residual *SD*; the example regresses reported weight on measured weight (the swapped case is then a high-leverage point); and lists of models give the number of down-weighted cases in one sentence. Plan (2026-11-29):
  - Why now: `rlm` objects inherit from `lm`, so `apa_parameters(rlm_fit)` already gives an ordinary-looking table (with an OLS-style *&beta;*) and nothing in the note says that the fit is robust. `lmrob` objects do not inherit from `lm`, so `apa_parameters()` gives an error.
  - Checked (2026-11-29, robustbase installed, MASS 7.3): `parameters::model_parameters()` handles both (*t* tests with *n* &minus; *p* df; for `rlm`, the *SE*s are those of `summary.rlm()`, and the *p*-values are computed by parameters, because MASS gives none). `rlm` records its estimator in the call (`psi`, e.g., `MASS::psi.bisquare`; `method = "M"` (default, Huber) or `"MM"`). `lmrob` records `control$method` (`"SM"`: an S-estimate followed by M-estimation, i.e., MM), `control$psi` (`"bisquare"`), and `control$cov` (`.vcov.avar1`). `summary(lmrob)` gives the robust *R*^2^ of Renaud and Victoria-Feser (2010), which `performance::model_performance()` reports as `R2` (and `R2_adjusted`). `anova(m0, m1)` for `lmrob` models gives robust Wald *&chi;*^2^ tests (`test = "Deviance"` for robust deviance tests). `performance::test_wald()` gives ordinary *F* tests for both classes, which are not robust and should not be used.
    1. `apa_parameters.rlm()` and `apa_parameters.lmrob()`: the `lm` layout (*B*, *SE*, *t*(*df*), *p*) without *&beta;* by default (standardizing a robust fit with the OLS formula is misleading; allow it on request only if parameters' robust standardization is suitable, otherwise leave it out). Use `pretty_parameter_names()`.
    2. Note (`model_sentences`): the estimator and its weight function, e.g., "Estimates are from a robust regression using M-estimation with Huber weights (Huber, 1964)" for the `rlm` default, "...using MM-estimation with bisquare weights (Yohai, 1987)" for `lmrob` and `rlm(method = "MM")`. Say how the standard errors were computed (`rlm`: asymptotic; `lmrob`: robust covariance), give *N*, and, if any, the number of cases with weights near 0 (e.g., below .10), which are effectively excluded. Warn in the note (or with `cli::cli_warn()`) if `rlm` did not converge (`fit$converged`).
    3. `apa_performance.lmrob()`: robust *R*^2^ (labeled *R*^2^~robust~, defined with the Renaud & Victoria-Feser citation through `use_pseudo_r2()`), adjusted robust *R*^2^, and the robust residual scale (`Sigma`, labeled *&sigma;*~robust~ or defined in the note). `apa_performance.rlm()`: the robust residual scale only by default (`rlm` has no *R*^2^, and its *AIC* from `performance` assumes normal errors, so leave it out of the defaults).
    4. Comparisons: `lmrob` models with robust Wald tests from `anova.lmrob()` (*&chi;*^2^, *df*, *p*), in a branch of `apa_performance_comparison()` like the one for `rq`; `rlm` models compared without tests (like GAMs and quantile regressions), by the robust scale. Lists side by side in `apa_parameters()` should then work.
    5. References (DOIs checked 2026-11-29) for `inst/apa7.bib` (via the apa7 Zotero collection, then copy to `vignettes/articles/apa_more.bib`) and `@references`: Huber, P. J. (1964). Robust estimation of a location parameter. *The Annals of Mathematical Statistics, 35*(1), 73–101. doi:10.1214/aoms/1177703732. Yohai, V. J. (1987). High breakdown-point and high efficiency robust estimates for regression. *The Annals of Statistics, 15*(2), 642–656. doi:10.1214/aos/1176350366. Renaud, O., & Victoria-Feser, M.-P. (2010). A robust coefficient of determination for regression. *Journal of Statistical Planning and Inference, 140*(7), 1852–1862. doi:10.1016/j.jspi.2010.01.008.
    6. Example and article: `carData::Davis` (measured and self-reported weight of 200 people who exercise regularly, from a study of body image; Davis, C. (1990). Body image and weight preoccupation: A comparison between exercising and non-exercising women. *Appetite, 15*(1), 13–21. doi:10.1016/0195-6663(90)90096-Q, for `vignettes/articles/refs.bib`). One woman's weight and height were swapped in data entry (case 12: 166 kg measured, 56 kg reported), which distorts the OLS fit of `weight ~ repwt * sex`. A "Robust Regression" section in regression.qmd, near "Quantile Regression": OLS and robust tables side by side (`apa_parameters(list(OLS = ..., Robust = ...))` if mixing classes works, otherwise one after the other), the note, and the number of down-weighted cases. Confirm the size of the distortion when implementing (with `weight ~ repwt + sex`, OLS and robust slopes differ only slightly).
    7. robustbase in Suggests (MASS is already there); guarded examples and tests (`test-robust.R`): note text for each estimator, no *&beta;* by default, robust *R*^2^ against `summary(fit)$r.squared`, robust Wald test against `anova.lmrob()`, `rlm` lists without tests, names with spaces, non-convergence; NEWS under "New models" (and under bug fixes: `rlm` tables no longer look like OLS tables).
    8. Not included: `robustbase::glmrob`, `robust::lmRob`, quantile-based or rank-based regression (`Rfit`), and robust mixed models (`robustlmm`, added 2026-12-24).
  - Effort: about half a day.
  - Quantile regression plan (done 2026-11-28; kept for reference). What exists now: `parameters::model_parameters()` handles `rq` (*B*, *SE*, CI, *t*, *df*, *p*; Wald) and `rqs` (same, plus `Component` = "tau (0.25)"); `performance::model_performance(rq)` gives *AIC*, *BIC*, *R*^2^ (which one is unverified), *RMSE*; `apa_parameters(rq)` currently errors with no method; quantreg often warns "Solution may be nonunique".
    1. `apa_parameters.rq()`: the `lm` layout (*B*, *SE*, *t*(*df*), *p*, optional CI), no *β* by default. Note gives *τ* and the SE method. Add an `se` argument passed to quantreg (default `"nid"`), since quantreg's default for *n* < 1,000 (rank inversion) gives CIs without *SE*s. Cite Koenker & Bassett (1978) via Zotero → `inst/apa7.bib`.
    2. `rqs` (several *τ*): side-by-side column spanners per *τ* by default (reuse multiple-group lavaan spanners); `quantiles = "rows"` for heading rows. Later, maybe an OLS comparison column.
    3. `apa_performance.rq()`: Koenker–Machado (1999) *R*^1^ and *AIC*; check what `performance` computes, compute *R*^1^ in apa7 if needed; define *R*^1^ in the note.
    4. Lists of `rq` models: compare by *R*^1^ and *AIC* without nested tests (like GAMs); `quantreg::anova.rq()` Wald tests later (done 2026-12-14: Wald *F* tests in the rows layout and in `apa_performance_comparison()`, with the table's `se`; lists of `rqs` models give an error, since `anova.rq()` of two `rqs` fits tests equal slopes across quantiles, not nested models). `performance_layout = "rows"` should work for free.
    5. quantreg in Suggests; guarded examples and tests (one *τ*, several *τ* in both layouts, SE method in note, *R*^1^ vs hand calculation, nonunique warning); regression.qmd section (e.g., `psych::sat.act` ACT ~ education at *τ* = .25, .50, .75); NEWS. About a day of work.
- [x] Beta regression (`betareg::betareg`) for proportions and rates (done 2026-11-28; the plan is kept for reference). Differences from the plan: `model_parameters()` needs `component = "all"` for the precision model, and a constant precision has an identity link (so *&phi;* is on its own scale). Plan (2026-11-28):
  - Model: a mean model (logit link by default) and a precision model (*&phi;*, log link), which is either a constant (`y ~ x`) or has its own predictors (`y ~ x | z`). The outcome must be strictly between 0 and 1. betareg is not installed on the development machine yet; check the assumptions below against its output once it is.
  - Expected from easystats (verify): `parameters::model_parameters()` returns both parts with a `Component` column (conditional and precision) and Wald *z* tests; `performance::model_performance()` gives *AIC*, *BIC*, and betareg's pseudo-*R*^2^ (the squared correlation of the linear predictor and the link-transformed outcome); `performance::test_likelihoodratio()` compares nested models.
    1. `apa_parameters.betareg()`: the mean model and the precision model under heading rows ("Mean model" and "Precision model"), as for the count and zero models of `pscl` (reuse that code). Columns *B*, *SE*, Exp(*B*), *z*, *p*. With a logit mean link, the exponentiated mean coefficients are labeled *OR* (the multiplicative change in the odds of the mean proportion, *&mu;* / (1 &minus; *&mu;*)); other links (probit, cloglog) get no exponentiated column by default. The precision coefficients are on the log scale and are not exponentiated. A constant precision is one row, *&phi;*, with its estimate and *SE* but no test, as for ordinal thresholds. Arguments: `exponentiate = NULL` (TRUE for a logit link), `component_headings = TRUE`. Use `pretty_parameter_names()` for names with spaces.
    2. Note (`model_sentences`): "Estimates are from a beta regression (Ferrari & Cribari-Neto, 2004; Smithson & Verkuilen, 2006) with a logit link for the mean and a log link for the precision. Mean coefficients are log odds of the mean proportion. Higher precision means less variability around the mean." Give *N*.
    3. `apa_performance.betareg()`: `R2` (betareg's pseudo-*R*^2^, labeled *R*^2^~pseudo~ and defined in the note with the Ferrari & Cribari-Neto citation) and `AIC` by default; `"all"` adds *BIC*.
    4. Comparisons: add `"betareg"` to `has_fixed_dispersion()` so that nested models are compared with likelihood ratio tests (check against `lmtest::lrtest()`); lists side by side in `apa_parameters()` with both headings in each model.
    5. References (DOIs checked 2026-11-28) for `inst/apa7.bib` and `@references`: Ferrari, S. L. P., & Cribari-Neto, F. (2004). Beta regression for modelling rates and proportions. *Journal of Applied Statistics, 31*(7), 799–815. doi:10.1080/0266476042000214501. Smithson, M., & Verkuilen, J. (2006). A better lemon squeezer? Maximum-likelihood regression with beta-distributed dependent variables. *Psychological Methods, 11*(1), 54–71. doi:10.1037/1082-989X.11.1.54. Cite the software in the article: Cribari-Neto, F., & Zeileis, A. (2010). Beta regression in R. *Journal of Statistical Software, 34*(2). doi:10.18637/jss.v034.i02.
    6. Example and article: `betareg::ReadingSkills`, the reading accuracy of 44 children with and without dyslexia by nonverbal IQ, from Smithson and Verkuilen (2006): `accuracy ~ dyslexia * iq | dyslexia + iq`. A "Beta Regression" section in regression.qmd after "Count Regression", with the table, the fit, and a comparison of constant and modeled precision. Mention the Smithson–Verkuilen transformation, (*y*(*n* &minus; 1) + .5) / *n*, for outcomes with exact 0s and 1s.
    7. betareg in Suggests; guarded examples and tests (`test-betareg.R`): headings and *OR* label, constant precision row, other links, note text, pseudo-*R*^2^ against `fit$pseudo.r.squared`, likelihood ratio test against `lmtest::lrtest()`, names with spaces, lists; NEWS.
    8. Not included: zero- and one-inflated beta models (gamlss, brms), `betatree`/`betamix`, and bias-corrected fits beyond what `parameters` reports. Check whether glmmTMB models with `family = beta_family()` already work through the glmmTMB methods (dispersion heading and label), and say so in the article.
  - Effort: about half a day, once betareg is installed.
- [x] GEE, panel and fixed-effects, and instrumental-variable models (`geepack`, `fixest`, `ivreg`), through separate methods
  - [x] GEE models (`geepack::geeglm`) first (done 2026-11-29; the plan is kept for reference). Differences from the plan: checked with geepack 1.3.13, where the expectations held; `correlation_rows = NULL` shows a single *&alpha;* by default and unstructured correlations only on request; the scale parameter is not shown; `geepack::QIC()` refits the model from its call, so the call gets the formula and data themselves first (otherwise it fails for models fit inside functions); no `gee::gee` guard, because `geeglm` objects also have class `gee`. Plan (2026-11-29):
    - Why now: GEE is the usual population-average model for clustered and longitudinal data (students in schools, repeated measures) when the cluster-specific effects of a mixed model are not the question. `geeglm` objects inherit from `glm`, so they probably reach `apa_parameters.glm()`, `apa_performance()`, and the list rows of `glm` models without an error, and the result is likely wrong in ways the table does not show: the note does not say that the standard errors are robust (sandwich) estimates or name the working correlation, binomial and Poisson lists get likelihood ratio tests and *AIC* (`has_fixed_dispersion()` is TRUE for them), but GEE has no likelihood. geepack is not installed on the development machine yet; check everything below against its output once it is.
    - Expected from geepack and easystats (verify): class `c("geeglm", "gee", "glm", "lm")`. `summary(fit)` gives Estimate, Std.err (robust, `std.err = "san.se"` by default; also `"jack"`, `"j1s"`, `"fij"`), Wald (a 1-df *&chi;*^2^), and Pr(>|W|); the estimated scale; the correlation structure (`corstr`: `"independence"`, `"exchangeable"`, `"ar1"`, `"unstructured"`, `"userdefined"`) with its estimated parameters (*&alpha;*); the number of clusters and the maximum cluster size. `geepack::QIC(fit)` gives QIC, QICu, the quasi-likelihood, CIC, and QICC. `anova(fit1, fit2)` gives a multivariate Wald test of the added terms (*&chi;*^2^, *df*, *p*). Check what `parameters::model_parameters()` reports for `geeglm` (robust *SE*s? *z* or *&chi;*^2^? *df*?) and whether `performance::model_performance()` gives QIC or a misleading *AIC*/*R*^2^.
      1. `apa_parameters.geeglm()`: the `glm` layout (*B*, *SE*, Exp(*B*) labeled *OR*/*IRR*/*RR* by link as for `glm`, *z*, *p*), with *z* = *B*/*SE* from the robust *SE* (equivalent to geepack's 1-df Wald *&chi;*^2^, and consistent with the other tables). Optional rows below the coefficients for the working correlation parameters (e.g., *&alpha;* for exchangeable and AR(1); omitted for independence; unstructured correlations only on request, since there are *T*(*T* &minus; 1)/2 of them) and the scale, with estimates and *SE*s but no tests, like ordinal thresholds. Use `pretty_parameter_names()`.
      2. Note (`model_sentences`): "Estimates are from generalized estimating equations (Liang & Zeger, 1986) with a logit link and an exchangeable working correlation (*&alpha;* = .32), fit with geepack (Halekoh et al., 2006). Standard errors are robust (sandwich) estimates. *N* = 2,148 observations in 537 clusters (up to 4 per cluster)." Name the other `std.err` options when used ("jackknife").
      3. `apa_performance.geeglm()`: QIC and QICu by default (from `geepack::QIC()`, defined with Pan, 2001, in the note), CIC with `"all"`. No *AIC* or likelihood-based *R*^2^ unless performance gives a defensible GEE *R*^2^ (check; otherwise leave it out).
      4. Lists and comparisons: add `geeglm` to `list_row_defaults()` (TAB-7) with fit = QIC (no change statistic), test = multivariate Wald *&chi;*^2^ from `anova(prev, next)`, and model 1 tested against a model with only a constant fit with the same `id` and `corstr` (refit with `stats::update(fit, . ~ 1)`; check that it works with geepack's `id` evaluation). Make sure `has_fixed_dispersion()` returns FALSE for `geeglm` so that no likelihood ratio test is computed, and add a `geeglm` branch to `apa_performance_comparison()` (QIC and Wald tests). Note sentence for the test row: "*&chi;*^2^ = Wald test of the terms added to the previous model."
      5. References (check DOIs when implementing) for `inst/apa7.bib` (through the apa7 Zotero collection; then copy to `vignettes/articles/apa_more.bib`) and `@references`: Liang, K.-Y., & Zeger, S. L. (1986). Longitudinal data analysis using generalized linear models. *Biometrika, 73*(1), 13–22. doi:10.1093/biomet/73.1.13. Pan, W. (2001). Akaike's information criterion in generalized estimating equations. *Biometrics, 57*(1), 120–125. doi:10.1111/j.0006-341X.2001.00120.x. Halekoh, U., Højsgaard, S., & Yan, J. (2006). The R package geepack for generalized estimating equations. *Journal of Statistical Software, 15*(2). doi:10.18637/jss.v015.i02.
      6. Example and article: `geepack::ohio` (wheezing at ages 7–10 in 537 children, by age and maternal smoking; from the Harvard Six Cities study) or another geepack data set closer to education if one exists (check). A "Generalized Estimating Equations" section in multilevel.qmd after the mixed models (GEE as the population-average alternative), with the table, the note, a list comparing nested models, and a sentence contrasting GEE and mixed-model coefficients for non-identity links.
      7. geepack in Suggests; guarded examples and tests (`test-geeglm.R`): robust *SE*s against `summary(fit)`, *z*^2^ against geepack's Wald, correlation rows by `corstr`, *OR* labels, note text (link, correlation, clusters, *N*), QIC against `geepack::QIC()`, list rows (QIC and Wald test rows, model 1 against the null), no likelihood ratio test or *AIC* anywhere, names with spaces; NEWS under "New models" (and a bug fix if `geeglm` tables were silently wrong before); checklist row.
      8. Not included: `gee::gee` (give a clear error through `unsupported_reasons` if it reaches a wrong method), `geepack::geese` and `ordgee`, `glmtoolbox::glmgee`, and GEE with time-varying weights. `fixest` and `ivreg` stay for later.
    - Effort: about a day, once geepack is installed.
  - [x] Instrumental-variable and fixed-effects models (`ivreg`, `fixest`). Done 2026-12-06 (ivreg 0.6.8, fixest 0.14.2; the plan is kept for reference). Differences from the plan: `performance::model_performance()` fails for `ivreg` models with more than one instrumented predictor, so the tests of the instruments come from `summary(fit, diagnostics = TRUE)` (and `fixest::fitstat()`), in a table with one row per test (TAB-8 columns: Test, Statistic, *df*, *p*) and a note record (`table = "iv_tests"`); *R*^2^ is not offered for IV models at all; endogenous predictors are named in the note only; fixest 0.14 uses ordinary (IID) standard errors by default, not clustered ones, so the note reads the type from the covariance matrix (`vcov_type`); dropped fixed-effect groups are counted by levels, because `obs_selection` mixes them with observations dropped for missing values; fixest IV models are recognized by `iv_endo_names` (`fit$iv` is `NULL`); `fixest_multi` objects were added 2026-12-13 (lists named for the outcome, sample, or right-hand side that differs; Wald tests only when the right-hand sides differ; an error when more than one differs), and the first-stage table (step 6) on 2026-12-08. Plan (2026-12-06):
    - Decision: two methods that share helpers, not one generic method. `ivreg` objects (from the ivreg package and from the older `AER::ivreg()`, both class `"ivreg"`) and `fixest` objects (`feols()`, `feglm()`, `fepois()`, with or without an IV part) store their instruments, fixed effects, and standard errors differently, so each class gets `apa_parameters()` and `apa_performance()` methods. Shared helpers write the IV note sentences and the instrument diagnostics, so both classes say the same things in the same words.
    - Why now: these are the usual models for causal questions in education policy research: the returns to schooling instrumented by college proximity, and school or state fixed effects for class size, funding, or policy changes. Both classes give the "no table" error now. Also, `apa_performance_comparison()` accepts lists of `ivreg` models without an error and gives an invalid *F*: for two `AER::ivreg()` fits of the cigarette demand example, it showed *F* = 1.99 from the change in *R*^2^, where `anova(m1, m2)` gives the Wald *F* = 1.38. *R*^2^ is not a valid basis for nested tests of IV models (it can even be negative).
    - Checked (2026-12-06, `AER::ivreg()` with AER 1.2.17, parameters 0.31.0, performance 0.20.0; neither the ivreg package nor fixest is installed yet): `parameters::model_parameters()` gives *t* tests with the residual *df* and takes `vcov = "HC1"` (robust *SE*s and tests). `performance::model_performance()` gives *AIC*, *BIC*, *R*^2^, adjusted *R*^2^, *RMSE*, *&sigma;*, Sargan's test, the Wu–Hausman test, and the weak-instruments test with their *p*-values, the same values as `summary(fit, diagnostics = TRUE)`, which also gives their *df* (weak instruments *F*(2, 44), Wu–Hausman *F*(1, 44), Sargan *&chi;*^2^(1)). `insight::find_formula()` returns the conditional and instrument formulas. Expected for fixest (verify once installed): class `"fixest"` (and `"fixest_multi"` for several outcomes or samples), `model_parameters()` with fixest's own *SE*s (clustered by the first fixed effect by default), `fixest::fitstat()` for the within *R*^2^, the first-stage *F* (`ivf`, `ivwald`), Wu–Hausman (`wh`), and Sargan (`sargan`), and `fixest::fixef()` and `fit$fixef_sizes` for the fixed effects and their numbers of levels.
      0. [x] Done 2026-12-06 (for every class without an `apa_performance()` method, through `stop_no_comparison()`; lists already gave the "no table" error). Now, before the methods: make `apa_performance_comparison()` and the list rows of `apa_parameters()` give a clear error for `ivreg` and `fixest` models (`stop_unsupported()`-style, through `unsupported_reasons`), so that no invalid *F* is shown in the meantime. NEWS bug fix. A few lines and a test; it can be done on its own.
      1. `apa_parameters.ivreg()`: the `lm` layout (*B*, *SE*, *t*(*df*), *p*), without *&beta;* by default (standardizing a 2SLS fit with the OLS formula is misleading; leave it out unless parameters' standardization is valid for IV models). Arguments passed to `model_parameters()` through `...` as for `lm` (e.g., `vcov = "HC1"`, described in the note with `describe_vcov()`). Endogenous predictors are marked in the table (a superscript letter, or the note only; decide when the table can be seen) and named in the note.
      2. `apa_parameters.fixest()`: the same layout, and for `feglm()` and `fepois()` the `glm` columns (Exp(*B*) labeled *OR* or *IRR* by link, *z* or *t* as fixest reports). Absorbed fixed effects have no rows; the note names them and their numbers of levels. For fixest IV models (`y ~ x | fe | endo ~ inst`), the same IV note as `ivreg`. `fixest_multi` objects become lists of models (side by side or in the rows layout).
      3. Note (`model_sentences`), shared: "Estimates are from two-stage least squares regression, with Price instrumented by the tax difference and the cigarette tax." For fixest: "...with fixed effects for school (80 levels)." Standard errors: "Standard errors are clustered by school (80 clusters)" when fixest clusters them (its default for models with fixed effects, which users often do not notice, so the note must always say how *SE*s were computed), heteroskedasticity-consistent when `vcov` asks for it, and nothing otherwise. Cite the package (fixest: Bergé, 2018; ivreg: Fox, Kleiber, & Zeileis, 2024, or Kleiber & Zeileis, 2008, for AER). Give *N* (and for fixest, the observations dropped because their fixed-effect group has no variation in the outcome, which fixest reports in `fit$fixef_removed`).
      4. `apa_performance.ivreg()` and the IV part of `apa_performance.fixest()`: the instrument diagnostics by default, each with its *df*: the weak-instruments (first-stage) *F* for each endogenous predictor, the Wu–Hausman *F*, and Sargan's *&chi;*^2^ (only for overidentified models, with more instruments than endogenous predictors), with *p*-values, defined in the note (Stock & Yogo, 2005, for weak instruments). *&sigma;*~*e*~ too; *R*^2^ only on request, with a note that it is not a measure of the fit of an IV model. Non-IV fixest models: *R*^2^ and within *R*^2^ (for OLS), or *AIC* and a pseudo-*R*^2^ (for `feglm()`), from `fixest::fitstat()`.
      5. Comparisons and lists (TAB-7): `ivreg` models with the Wald *F* of `anova(m1, m2)` (check that it uses the model's `vcov`); the first model tested against a model with only a constant if `null_model()` can refit one with the same instruments, otherwise no first test row (a CONVENTIONS exception to record under TAB-7). fixest models with `fixest::wald()` of the added terms (verify), and without tests when the models differ in their fixed effects or *SE*s. No *R*^2^ or &Delta;*R*^2^ rows for IV models; the columns layout gets their own fit statistics, as for GEE.
      6. [x] Done 2026-12-08 (`stage = c("second", "first")` for `ivreg` and `fixest`; `ivreg` first stages are refit with `lm()` on the instrument formula, fixest's are the stored `iv_first_stage` models). Optional first-stage table: `apa_parameters(fit, stage = "first")` for the regressions of the endogenous predictors on the instruments and exogenous predictors (one block per endogenous predictor, under headings), because many papers show them. Leave it for later if it complicates the methods.
      7. References (check DOIs when implementing) for `inst/apa7.bib` (through the apa7 Zotero collection; then copy to `vignettes/articles/apa_more.bib`) and `@references`: Bergé, L. (2018). Efficient estimation of maximum likelihood models with multiple fixed-effects: The R package FENmlm (CREA Discussion Paper No. 13). University of Luxembourg. Fox, J., Kleiber, C., & Zeileis, A. (2024). *ivreg: Instrumental-variables regression by '2SLS', '2SM', or '2SMM', with diagnostics* (R package; check the current version and title). Kleiber, C., & Zeileis, A. (2008). *Applied econometrics with R*. Springer. doi:10.1007/978-0-387-77318-6. Stock, J. H., & Yogo, M. (2005). Testing for weak instruments in linear IV regression. In D. W. K. Andrews & J. H. Stock (Eds.), *Identification and inference for econometric models* (pp. 80–108). Cambridge University Press. doi:10.1017/CBO9780511614491.006.
      8. Examples and article: a new section of regression.qmd, "Instrumental Variables and Fixed Effects". IV: `ivreg::SchoolingReturns` (Card, 1995: log wages on years of education, instrumented by growing up near a four-year college, with experience, race, and region; for `vignettes/articles/refs.bib`: Card, D. (1995). Using geographic variation in college proximity to estimate the return to schooling. In L. N. Christofides, E. K. Grant, & R. Swidinsky (Eds.), *Aspects of labour market behaviour* (pp. 201–222). University of Toronto Press). Fixed effects: `AER::STAR` (Tennessee class-size experiment): kindergarten reading on class type with school fixed effects (80 schools) and *SE*s clustered by school, compared with the same model without fixed effects. AER is already in `Config/Needs/website`.
      9. fixest and ivreg in Suggests (the user installs them); guarded examples and tests (`test-ivreg.R`, `test-fixest.R`): coefficients and *SE*s against `summary()`, robust and clustered *SE*s against fixest and `sandwich`, note text (instruments, fixed effects with levels, clustering), diagnostics against `summary(fit, diagnostics = TRUE)` and `fixest::fitstat()`, `AER::ivreg()` giving the same table as `ivreg::ivreg()`, list rows, the comparison error gone, names with spaces; NEWS under "New models" and the bug fix of step 0; checklist rows for `ivreg` and `fixest` in this file; TAB-9 registry entries.
      10. Not included: `plm` (panel models with random effects and first differences), `lfe` (superseded by fixest), `estimatr`, LIML and GMM estimators, the robust 2SM and 2SMM fits of the ivreg package (give a clear error or say so in the note; check `fit$method`), and fixest's event-study and staggered difference-in-differences helpers (`sunab()`, `i()` interactions shown as many rows; check what the table looks like and decide then).
    - Effort: step 0 about an hour; `ivreg` about half a day; `fixest` about a day, once both packages are installed.
- [x] Mediation (`mediation::mediate`): ACME, ADE, and total effect with CIs (beyond `lavaan`'s defined parameters). Done 2026-12-03: `apa_parameters.mediate()`, and a Mediation article that also shows the lavaan route; sensitivity analysis (`mediation::medsens()`) done 2026-12-03
- [x] Cluster analysis (`parameters::cluster_analysis()`): done 2026-12-05, `apa_clusters()`
- [x] Bayesian models (`brms`, `rstanarm`) via `bayestestR`. Stage 1 done 2026-12-05: `apa_parameters()` and `apa_performance()` for `stanreg` and `brmsfit` (posterior medians, ETI credible intervals, *pd*; note with sampling, priors, and convergence). Stage 2 done 2026-12-05: random effects of mixed models (posterior medians and CrIs of SDs and correlations, from the draws), exponentiated coefficients for logit and log links, differences in ELPD from the best model (`loo::loo_compare()`) in comparisons, and BayesFactor tests in `apa_htest()`. brms tests use the cmdstanr backend when CmdStan is installed (rstan 2.32 cannot compile models on the development machine). Extras done 2026-12-06: brms priors in the note (from `bayestestR::describe_prior()`, since parameters reports none for brms models) and a test of brms factor-level names. Checked against the posterior draws 2026-12-22 (ordinal and multivariate models corrected; the note says when a distributional model has coefficients that are not shown). Possible later additions: the coefficients of distributional brms models, and BayesFactor model comparisons (`anovaBF()`, `regressionBF()`)
- [x] Survey-weighted GLMs (`survey::svyglm`). Done 2026-12-06: design-based *SE*s and *t* tests on the design *df*; a note describing the design (strata, PSUs, stages, weights, FPC) or its replicate weights, with *N* and the sum of weights; weighted *R*^2^ or Nagelkerke's pseudo-*R*^2^ (`survey::psrsq()`) and design-based *AIC*; comparisons by Wald *F* tests of added terms (`survey::regTermTest()`). `apa_anova()` done 2026-12-13: design-based Wald *F* tests of each term from `car::Anova(test.statistic = "F")` (Type II by default, or Type III; the same tests as `regTermTest()`), through `apa_anova_mixed()`, without sums of squares or effect sizes. `svyolr` done 2026-12-13 (estimates and *t* tests from `summary()`, because `parameters::model_parameters()` gives wrong *t* values for `svyolr`; *N* from the fitted values, because `nobs()` gives the sum of the weights; McFadden's *R*^2^ from the weighted deviances of the model and a thresholds-only refit). `svycoxph` done 2026-12-14 (hazard ratios with design-based *SE*s and *z* tests, as `summary()` gives them; *N* from `fit$n`, because `nobs()` of Cox models is the number of events; the weighted concordance, since there is no likelihood, *AIC*, or `psrsq()`; design-based Wald *F* tests in lists, with the first model tested by `regTermTest()` of all its terms)
- [x] Pooled models after multiple imputation (`mice`: `mira` and `mipo`). Done 2026-12-08: coefficients pooled with Rubin's rules, with each coefficient's Barnard–Rubin *df* in a *df* column and CIs on the same *df*; Exp(*B*) for logit and log links; an optional `FMI` column; a note with *m*, the pooling rules, the link of `glm` analyses, and *N*; pooled *R*^2^ and adjusted *R*^2^ (`mice::pool.r.squared()`) for `lm` analyses, and an error for `glm` analyses that points to `D1()` comparisons; lists and `apa_performance_comparison()` with `D1()` pooled Wald *F* tests. Estimates come from `summary(mice::pool())`, not parameters, because `parameters::model_parameters(mira)` drops terms with backticked names (e.g., `body mass`) and its `exponentiate` fails (worth reporting to easystats). The article example uses `mice::nhanes2` (*m* = 20) rather than `popmis`, which is multilevel. Not included: variance components of pooled mixed models, pooled ordinal and multinomial models, `apa_anova()` of pooled models, and imputations from Amelia, mitml, or miceadds.

#### Ideas / backlog

- [x] **Variable labels for every table** (after 0.3.0; decided 2026-11-26; done 2026-12-03: `apa7_defaults(labels = )` and `labels` in every table function, recorded as FMT-9; SPSS/haven label attributes left for later). `column_formats(labels = c(ses = "Socioeconomic status"))`, set for all tables with `apa7_defaults(column_formats = )`, becomes the default `labels` of every table function (`apa_parameters()`, `apa_descriptives()`, `apa_cor()`, `apa_reliability()`, `apa_chisq()`, and others). A `labels` argument in a call overrides it, and `format_variable_names` handles variables without a label. The `labels` property exists but is not used yet.
- [x] **Label attributes from SPSS and haven data** (idea, 2026-12-03; done 2026-12-03: on by default, `apa7_defaults(label_attributes = FALSE)` to ignore them, recorded in FMT-9). Data imported with haven or labelled carry a `"label"` attribute on each column. Use it as a variable's label after the labels of the call and the defaults, and before its formatted name (FMT-9), in data tables and, through `insight::get_data()`, in model tables. Decide whether it is on by default.
- [x] **Variable formatter that leaves display names alone** (after 0.3.0; found 2026-11-30; done 2026-12-02: sentence case for code-like names, display names kept, recorded as FMT-8, and `apa_cor()` has `format_variable_names`). The `Variable` column format title-cases every name: "Reading comprehension" becomes "Reading Comprehension", "Weight (1000 lbs)" becomes "Weight (1000 Lbs)", and "x1" becomes "X 1". Reformat only code-like names (e.g., snake_case or a single lowercase word, without spaces), and check which case APA tables use for stub entries. Then give `apa_cor()` `format_variable_names = TRUE`, which ends the ARG-2 exception in `dev/CONVENTIONS.md`. Do it with, or before, variable labels for every table. Affects `apa_descriptives()`, `apa_chisq()`, `apa_reliability()`, `apa_loadings()`, and model terms, so NEWS.
- [x] **Leave the constant's β blank** (after 0.3.0; decided 2026-12-01; done 2026-12-03, recorded as FMT-10). With "basic" standardization, the constant's β is 0 by construction (its model-matrix column has an *SD* of 0), but tables show it as ".00", which looks like an estimate. Set the constant's `Std_Coefficient` to `NA` in `apa_parameters.lm()` and `apa_parameters.glm()` (`R/tables.R`), and in `mlm_std_coefficients()` (`R/mlm.R`), so lists of models get it too. `lavaan` standardized intercepts are real estimates; leave them alone. Add a convention rule to `dev/CONVENTIONS.md`, tests, and a NEWS bullet; update README and article tables that show the ".00".
- [x] **`apa_supported_models()`** (idea, 2026-12-20; done 2026-12-20: a plain tibble with `class`, `apa_function`, `method`, `supported`, and `note`, recorded in RET-1 and TAB-9; `mediate` was found unchecked in the list of models and checked). Like `insight::supported_models()`. Build it from `checked_model_classes` in `R/unsupported.R` (TAB-9) so it can't get out of step with the code. Return a tibble with one row per class: `class`, the functions that support it (`apa_parameters`, `apa_performance`, ...), and whether it is supported directly or by inheritance. Include the inputs that aren't model classes (`htest`, `anova`/`car::Anova` tables, `psych::fa`/`principal`, `correlation`, `n_factors`) and the classes that are not supported (`unsupported_reasons`).
  - Decide: since it's not a table function, does it return a plain tibble (an exception to RET-1, to be recorded in CONVENTIONS) or an `apa7_tbl`?
  - Add a test that the "Models supported by parameters" checklist in this file matches the function's output, or generate that list from the function.
  - Help page, `_pkgdown.yml`, NEWS (new function).

### 0.3.0 (on CRAN, 2026-12)

#### Release checks

- [x] Second round of release checks for the work since 2026-11-23 (list rows, MANOVA, `mlm`, GEE, and the models before them): local `R CMD check --as-cran` (2026-11-29: a PDF-manual warning from Greek letters in the new Rd text and an example-timing note were fixed), all articles rendered (2026-11-29), NEWS "New models" regrouped, `cran-comments.md` updated. Push, pkgdown build, win-builder, R-hub, and `urlchecker::url_check()` were done before submission (results in `cran-comments.md`); 0.3.0 is on CRAN (2026-12).
- [x] Commit the current changes in `R/tables.R`, `vignettes/articles/multilevel.qmd`, and `vignettes/articles/regression.qmd`
- [x] Make the version numbers match (both are 0.2.0)
- [x] Make `apa_parameters()` handle `aov` objects correctly (they now return the `apa_anova()` table)
- [x] Put new model packages (e.g., `afex`, `car`, `glmmTMB`) in Suggests and guard them with `requireNamespace()` in examples and tests (`afex`, `car`, `glmmTMB`, `lme4`, `lmerTest`, `MASS`, `carData`, `ordinal`, and `sandwich` done)
- [x] Update NEWS.md with the new functions and methods
- [x] Run `R CMD check --as-cran` locally with 0 errors, 0 warnings, and 0 notes (clean on 2026-11-20 with R 4.6.2 on Windows). (An earlier size NOTE about `inst/doc/apa7.pdf` came from a stale `vignettes/apa7.pdf`, now deleted; the vignette is HTML only.) Issues fixed from the earlier 2026-11-20 check:
  - [x] Add `sandwich` to Suggests (the `vcov = "HC3"` example and two robust-SE tests fail without it) and guard those with `requireNamespace()` / `skip_if_not_installed()`
  - [x] Add `withr` to Suggests (used in tests)
  - [x] Replace non-ASCII characters in code with `\u` escapes in `R/formatting.R`, `R/tables.R`, and `R/anova.R`
  - [x] Document `include_names` in `matrix_display()`
  - [x] Remove `xfun` from Imports or use it
  - [x] Declare globals: `:=` in `apa_format_columns()` (replaced with `[[<-`), `Model` in `apa_parameters.list()`
  - [x] Shorten the long file path under `vignettes/apa7_files/libs/` (the build-ignore pattern is now `^vignettes/.*_files$`)
  - [x] Move packages used unconditionally in package code (`cli`, `knitr`, `snakecase`, `tidyselect`) from Suggests to Imports, and replace `R.utils::insert()` with a base helper
- [x] Run `devtools::check_win_devel()` and `rhub` checks (2026-11-21: rhub Linux and macOS arm64 pass; rhub Windows fails only because its runner's Quarto R session cannot find the temporary library, while win-builder builds the vignette fine; win-builder resubmitted after fixing the PDF manual and example timing)
- [x] Run `spelling::spell_check_package()` and `urlchecker::url_check()` (2026-11-20: no typos; terms added to `inst/WORDLIST`; redundant `doi.apa.org` URLs removed from `refs.bib`, whose DOIs remain)
- [x] Rebuild the pkgdown site and vignettes (deployed from `4b7c1ff` by the pkgdown workflow on 2026-11-21)
- [x] Update `cran-comments.md` (confirm the win-builder resubmission is clean before submitting)

#### easystats tables: 1. ANOVA tables

- [x] `aov` method: source table with *SS*, *df*, *MS*, *F*, *p*
- [x] Effect sizes from `effectsize`: η², partial η², generalized η², ω², ε², with optional two-sided CIs
- [x] `car::Anova` (Type II/III) support, also via `apa_anova(lm_fit, type = 2)`
- [x] `afex` (`afex_aov`) support for within-subjects and mixed designs, including sphericity corrections
- [x] Repeated-measures `aov` with `Error()` strata (Between/Within subjects heading rows)
- [x] `anova(m1, m2)` model comparison objects: give an error pointing to `apa_performance_comparison()`
- [x] Tests (`tests/testthat/test-anova.R`)
- [x] Vignette article (`vignettes/articles/anova.qmd`)
- [x] `lmerTest` ANOVA tables for mixed models (F tests with Kenward-Roger (default) or Satterthwaite df; Type III by default; partial effect sizes from *F* only on request)
- [x] Table note helper: type of SS and sphericity correction (e.g., "Greenhouse–Geisser corrected"). See **Table notes** below.
- [x] MANOVA (`manova`, `car::Anova` of `mlm` fits) (done 2026-11-29; the plan is kept for reference). Differences from the plan: partial *&eta;*^2^ is computed from the approximate *F* of the chosen statistic (for Pillai's trace, this equals effectsize's *V*/*s*), the test statistics are computed in apa7 from the SSP matrices (the approximations of `summary.manova()`), and `univariate = TRUE` returns the follow-ups instead of the multivariate table, because their columns differ. Plan (2026-11-29):
  - Why now: `apa_anova(manova_fit)` currently goes to the `aov` method (`manova` inherits from `aov`), and `mlm` fits from `lm(cbind(y1, y2) ~ ...)` are not handled. MANOVA is common in education and psychology papers, and the table is a variant of the existing ANOVA source table.
  - Checked (2026-11-29, `carData::Baumann`): `manova()` returns class `c("manova", "maov", "aov", "mlm", "lm")`; `summary(m)` gives Pillai's trace .41, approx. *F*(6, 124) = 5.30, *p* < .001 for `cbind(post.test.1, post.test.2, post.test.3) ~ group` (Wilks, Hotelling–Lawley, and Roy with `test =`). `lm(cbind(...) ~ group + pretest.1)` has class `c("mlm", "lm")`, and `car::Anova(ml, type = 2)` returns an `Anova.mlm` object (Pillai by default). `parameters::model_parameters()` gives Parameter, Statistic, df, df_num, df_error, *F*, *p* for both (plus a Residuals row for `manova`), and coefficients by Response for a plain `mlm`. `effectsize::eta_squared()` gives partial *&eta;*^2^ with one-sided CIs for both (`manova`: group .20; `Anova.mlm`: group .26, pretest.1 .52). `summary.aov(m)` gives the univariate ANOVA of each outcome.
    1. `apa_anova.manova()`, `apa_anova.mlm()` (through `car::Anova()`, with `type = 2` or `3` as for `lm`), and `apa_anova.Anova.mlm()`: one row per effect with the multivariate statistic (column named for it: *V* for Pillai, *&Lambda;* for Wilks, *T* for Hotelling–Lawley, *&theta;* for Roy), approx. *F*, *df*~1~, *df*~2~, *p*, and partial *&eta;*^2^ [CI]. No Residuals row. Argument `test = c("Pillai", "Wilks", "Hotelling-Lawley", "Roy")` (ARG-2/ARG-4 style: first value is the default), passed to `summary.manova()` or `car::Anova()`.
    2. Effect sizes from `effectsize::eta_squared()` (partial only; two-sided CIs as in the other ANOVA tables). Check that the multivariate *&eta;*^2^ matches the chosen test (effectsize computes it from *F*), and say in the note which it is.
    3. Note (`model_sentences` or the ANOVA note helper): the test statistic, the type of sums of squares (sequential for `manova`, Type II/III for `car::Anova`), the outcomes, and *N*. Cite Pillai (1955) for the default; Wilks (1932) if `test = "Wilks"`.
    4. Optional univariate follow-ups (`univariate = TRUE`): the ANOVA of each outcome under a heading row per outcome, reusing the `aov` table code (from `summary.aov()` for `manova`, from `car::Anova()` of each single-outcome `lm` for `mlm`). Mention in the article that follow-ups need their own error control.
    5. References for `inst/apa7.bib` (via the apa7 Zotero collection, then copy to `vignettes/articles/apa_more.bib`) and `@references`: Pillai, K. C. S. (1955). Some new test criteria in multivariate analysis. *The Annals of Mathematical Statistics, 26*(1), 117–121. doi:10.1214/aoms/1177728599 (checked 2026-11-29). Wilks, S. S. (1932). Certain generalizations in the analysis of variance. *Biometrika, 24*(3/4), 471–494 (check DOI).
    6. Example and article: `carData::Baumann` (66 children randomly assigned to three methods of reading instruction; Baumann, J. F., Seifert-Kessell, N., & Jones, L. A. (1992). Effect of think-aloud instruction on elementary students' comprehension monitoring abilities. *Journal of Reading Behavior, 24*(2), 143–172. doi:10.1080/10862969209547770, checked 2026-11-29, for `vignettes/articles/refs.bib`). A "Multivariate ANOVA" section in anova.qmd: the one-way MANOVA, a MANCOVA with `pretest.1` through `car::Anova()`, and the univariate follow-ups.
    7. Tests (`test-anova.R` or `test-manova.R`): each test statistic against `summary.manova()`, Type II/III against `car::Anova()`, partial *&eta;*^2^ against effectsize, note text, univariate follow-ups, names with spaces, carData/car skips; NEWS under "New models"; DOC references (DOC-5).
    8. Not included: repeated-measures MANOVA (`car::Anova(idata =, idesign =)`), discriminant function follow-ups, and Box's *M* test.
  - Effort: about a day.

#### easystats tables: 2. htest objects

- [x] `apa_htest()` for *t* tests (Welch, Student, one-sample), Wilcoxon (rank-sum, signed-rank), correlation (Pearson, Spearman, Kendall), and chi-square tests of independence
- [x] Effect sizes computed from the data with `effectsize` (Cohen's *d*, Hedges' *g*, rank-biserial *r*, Cramér's *V*, *φ*, Cohen's *w*), with two-sided CIs
- [x] Several outcomes stacked into one table (`y1 + y2 ~ group`)
- [x] Group-comparison table: *M* and *SD* by group (group spanners), plus *t*, *df*, *p*, *d*
- [x] Table note via `apa_note()`
- [x] Tests (`tests/testthat/test-htest.R`)
- [x] Paired *t* tests and Wilcoxon signed-rank tests of paired variables, with `Pair(pre, post) ~ 1` (*d*~av~ by default; *d*~z~, *d*~rm~, and *g* versions)
- [x] Accept a plain `htest` object (or a list of them), with effect sizes computed from what the object keeps (and the note saying so)
- [x] Vignette article (`vignettes/articles/htest.qmd`)

#### easystats tables: 3. Factor analysis (`apa_loadings()`)

- [x] Return an `apa7_tbl` like the other table functions
- [x] Support `psych::principal` in addition to `psych::fa`
- [x] Optional rows for variance explained (SS loadings, proportion, cumulative)
- [x] Optional factor correlation table for oblique rotations (`apa_factor_cor()`)
- [x] Tests (`tests/testthat/test-loadings.R`) and vignette examples (`vignettes/apa7.qmd`)
- [x] Vignette article (`vignettes/articles/factor-analysis.qmd`)
- [x] Rule above the variance rows in the flextable, so they stand apart from the loadings
- [x] Bold the largest loading in each row (optional, `bold_max = TRUE`)
- [x] Support `parameters::factor_analysis()` / `principal_components()` output directly

#### easystats tables: 4. More mixed-model classes

- [x] `glmmTMB` methods for `apa_parameters()` and `apa_performance()` (zero-inflation and dispersion parts under their own headings; only the conditional model exponentiated)
- [x] `nlme::lme` methods (nlme's df; residual correlation and variance structures as rows, named in the note)
- [x] Tests (`test-glmmtmb.R`, `test-nlme.R`)
- [x] For lists comparing models, allow for summaries like R2 and change in R2 to be reported in rows below random effects rather than as separate columns. `apa_parameters(performance_layout = "rows")`: a row per metric below each model's parameters (and random effects), with the value in the first value column; examples in the regression and multilevel articles.

#### easystats tables: 5. After CRAN

- [x] lavaan CFA/SEM tables (arrows in path labels; standardized estimates by default)
  - [x] Fit indices with `apa_performance()` (*χ*², CFI, TLI, RMSEA [90% CI], SRMR; scaled tests and robust indices for MLR/WLSMV; note with *N*, estimator, FIML)
  - [x] Parameter estimates with `apa_parameters()` (loadings, regressions, correlations, defined parameters under headings; standardized by default)
  - [x] Multiple-group models in `apa_parameters()` (groups side by side by default; stacked with `groups = "rows"`)
  - [x] CFA loading matrix with `apa_loadings()` (and latent correlations with `apa_factor_cor()`)
  - [x] Nested-model and measurement-invariance comparisons with `apa_performance_comparison()` (each model against the previous one)
- [x] Let `apa_cor()` accept output from `correlation::correlation()` (not yet: grouped, two-set, or Bayesian correlations)

#### easystats tables: 6. Other analyses reported by easystats

- [x] Descriptive and sample tables ("Table 1") with `apa_descriptives()`: *M* (*SD*) or *Mdn* (*IQR*) and *n* (%), a column for each group and the total, and optional tests of group differences (computed in apa7 rather than with `report::report_sample()`, so the layout and notes match the other tables)
  - [x] Ranges (`range = TRUE`), missing-value rows (`missing = "row"`), and Fisher's exact test for sparse tables (`categorical_test = "auto"`)
- [x] Estimated marginal means, contrasts, and simple slopes (post hoc tests, moderation) with `apa_means()`, `apa_contrasts()`, and `apa_slopes()`, from `modelbased::estimate_means()`, `estimate_contrasts()`, and `estimate_slopes()`: means with CIs, differences with adjusted *p*-values, heading rows for other `by` variables
  - [x] Cohen's *d* [CI] for contrasts (residual *SD* of `lm`/`aov` models, or `sd` for mixed models)
  - [x] Johnson–Neyman intervals in the `apa_slopes()` note (exact boundaries for a two-way interaction with a continuous moderator; identity-link models)
  - [ ] Possible additions: joint and omnibus tests. On hold (2026-12-05) until modelbased fixes its omnibus test: in modelbased 0.19.0, `estimate_contrasts(comparison = "omnibus")` gives the wrong degrees of freedom (e.g., *F*(3, 42) = 0.043 for a three-level factor in a one-factor `lm()`, where the ANOVA gives *F*(2, 42) = 0.065), apparently testing all pairwise differences as if independent. `comparison = "joint"` with `by` (simple-effects tests, one per level of `by`) gives correct *df*; when resumed, consider `joint_test = TRUE` in `apa_contrasts()` and `apa_means()` for those, and point to `apa_anova()` for omnibus tests without `by`. Done 2026-12-03: Johnson–Neyman intervals for link-function models, on the link scale
- [x] Reliability and item analysis with `apa_reliability()`: item *M*, *SD*, *r*~it~, and α if deleted; scale mean, α [CI], *ω*~total~, and mean inter-item *r*. Computed with `psych`, which covers what `performance`'s `cronbachs_alpha()`, `item_reliability()`, `item_difficulty()`, `item_discrimination()`, `item_intercor()`, and `item_omega()` report and adds the CI of α.
- [x] Generalized additive models (`mgcv::gam`, `mgcv::bam`): parametric and smooth terms under headings (*edf*, approximate *F* or *&chi;*^2^), adjusted *R*^2^ and deviance explained; lists compared by *R*^2^ and *AIC*
- [x] Collinearity diagnostics with `apa_collinearity()`, from `performance::check_collinearity()`: *VIF* [CI] and tolerance for each predictor, generalized *VIF*s, headings for model parts, bolded large *VIF*s
- [x] Factor retention with `apa_n_factors()` (from `parameters::n_factors()`): a row per method (numbers supported by the most methods bolded), or a row per suggested number (`table = "agreement"`); example in the factor-analysis article. (Correlation-matrix input is broken in parameters 0.30.0, so only data frames and `n_factors()` output are accepted.)
- [x] Meta-analyses (`metafor::rma()`): study-level effect sizes with weights and the pooled estimate, heterogeneity (*Q*, *I*², *τ*²) with `apa_performance()`, and meta-regressions (computed from the metafor object rather than `parameters`, which gives equal-effects inverse-variance weights rather than percentages and exponentiates only the pooled estimate)
  - [x] Multilevel models (`rma.mv` with nested random intercepts): variance components and multilevel *I*^2^ for each level
  - [ ] Possible additions: `rma.mv` with `~ inner | outer` structures (multivariate models) and `rma.mh`/`rma.peto`
  - [x] Subgroup analyses with `apa_subgroups()`: estimate per subgroup and the test of subgroup differences (separate or common *&tau;*^2^)
  - [x] Publication bias with `apa_publication_bias()`: Egger's test (with limit estimate), rank correlation test, trim and fill, and fail-safe *N* (`rma` models only)

#### Table notes

Tables record how they were made in an `apa_note` attribute, and `apa_note(tbl)` turns that record into note text in APA order (general note, then specific notes, then probability notes). The text is a starting point that authors can edit or add to.

- [x] ANOVA: `apa_anova()` records SS type, sphericity correction (afex), effect size (partial/generalized), and CI level; `apa_note()` writes the note
- [x] Check that `#| apa-note: !expr apa7::apa_note(tbl)` works with apaquarto's `apanote` filter (the table must be made in an earlier chunk)
- [x] Sphericity wording: afex corrects only within-subjects effects with more than two levels, so say "where applicable" or name the effects
- [x] Factor analysis: `apa_loadings()` records extraction method, rotation, `min_loading`, and `bold_max` (also `apa_factor_cor()`)
- [x] Regression: `apa_parameters()` records robust SE type (`vcov`), standardized coefficients, and star thresholds (reuse `apa_p_star_note()`)
- [x] `apa_flextable(x, note = TRUE)` adds the generated note as a footer line for plain Quarto, R Markdown, and Word (or `note = "text"` for custom text), like `apa_cor()`'s `note` argument
- [x] Column-format definitions: an `abbreviation` slot in `column_format()` (e.g., `*MSE*` = mean square error) so `apa_note()` defines every abbreviation used in a table's headers, for any table type
- [x] Give a clear message when the `apa_note` attribute has been lost (e.g., after `bind_rows()` or a join)
- [x] Citations in notes: references ship in `inst/apa7.bib` (exported from the apa7 Zotero collection, Better BibTeX keys); note functions write `cite()` markers, and `apa_note(citations = )` / `options(apa7.citations = )` writes them as Pandoc keys or text (`"auto"`: keys when rendering and the document's bibliography has the entry). `apa7_write_bib()` copies the file. Verified with apaquarto (HTML and Word, both the `apa-note` option and `apa_flextable(note = TRUE)`). When adding a cited method, add the reference to the Zotero collection, re-export `inst/apa7.bib`, and cite it with `cite("key")`. Before export, check the Zotero entry: sentence-case titles (Better BibTeX braces protect Title Case words from citeproc), full page ranges, article numbers as "Article 863", no trailing periods. A test checks that every key cited in the code is in `inst/apa7.bib`.

#### Ideas / backlog

- [x] Make a better contingency table article. `apa_chisq()` was rewritten (tibble output, `apa_note()`, percentages, Fisher's exact test), and `chisquare.qmd` was rewritten around it; its cell-statistics example moved to `summarize.qmd`.
- [x] Use examples and data sets relevant to psychology in all articles (e.g., data from `psych`, `psychTools`, `carData`, or simulated psychological variables), replacing general-purpose data sets like `mtcars`, `iris`, and `ToothGrowth`. Process the data so that variable names and factor levels are whole words and phrases that read well in tables.
  - [x] `anova.qmd`: `carData::Friendly` (one-way) and `carData::Adler` (factorial) replace `ToothGrowth`
  - [x] `correlations.qmd`: `psychTools::epi.bfi`
  - [x] `htest.qmd`: `psych::sat.act`, `psychTools::epi.bfi`, and `MASS::survey` replace `iris`, `ToothGrowth`, and `mtcars`
  - [x] `regression.qmd`: `carData::Cowles`, `MASS::quine`, and `carData::Wong` replace `mtcars` and `airquality`
  - [x] `summarize.qmd`: `psychTools::bfi` replaces `ggplot2::diamonds`
  - [x] `marginal-means.qmd`: `carData::Moore`, `psychTools::globalWarm`, `psych::Garcia`, and `MASS::anorexia` replace `ToothGrowth`, `mtcars`, and `MASS::birthwt`
  - Clearly not psychology (replace first):
    - [x] `chisquare.qmd`: `MASS::survey` and `carData::Cowles` replace `mtcars` and `warpbreaks` (article rewritten)
    - [x] `multilevel.qmd`: simulated daily-diary counts of drinks (intervention vs. control, weekday vs. weekend) replace `glmmTMB::Salamanders` in the count-outcome section
    - [x] `meta-analysis.qmd`: `metadat::dat.landenberger2005` (CBT and reoffending; odds ratios, sessions per week, and program purpose) replaces `metadat::dat.bcg`
    - [x] `lavaan.qmd`: `PoliticalDemocracy` is kept as is (decided 2026-11-25)
    - [x] `apa7.qmd` (the getting-started vignette): `psych::sat.act` replaces `mtcars`
  - Borderline (decide whether to keep):
    - [x] `htest.qmd`: `sleep` (extra sleep under two hypnotic drugs, 10 patients) in the paired and signed-rank tests. Psychopharmacology, but a drug trial rather than a psychological study. Kept as is (decided 2026-11-25)
    - [x] `regression.qmd`: `carData::BEPS` (vote by Euroscepticism and political knowledge) replaces `carData::Womenlf` in the multinomial section
    - [x] `regression.qmd`: `AER::Affairs` (extramarital affairs by marital happiness and religiousness) replaces `pscl::bioChemists` in the zero-inflated and hurdle section
    - [x] `descriptives.qmd` and `htest.qmd`: `MASS::survey` (statistics students' height, pulse, handedness, exercise, and smoking). Student data, but mostly physical measures. Kept as is (decided 2026-11-25)
  - Already psychology (no change needed): `factor-analysis.qmd` (`bfi`, `Harman74`), `reliability.qmd` (`bfi`), `lavaan.qmd` CFA (`HolzingerSwineford1939`), `multilevel.qmd` (`sleepstudy`, `VerbAgg`), `meta-analysis.qmd` (`dat.molloy2014`, `dat.konstantopoulos2011`), and `anova.qmd` (`Moore`, `obk.long`).
  - [x] Check the references added from memory against their sources: Cowles and Davis (1987), Wong et al. (2001), Hayes (2022), Garcia et al. (2010), Moore and Krupat (1971), and Hand et al. (1994).
  - [x] Check the references added from memory against their sources: Fox and Andersen (2006) and Fair (1978).
  - [x] `reliability.qmd`: `psychTools::bfi` with item wording from `bfi.dictionary` as row labels replaces `psych::bfi` item codes; data and methods cited
  - [x] Check the references added from memory against their sources: Cronbach (1951) and Kuder and Richardson (1937).
  - [x] Use new landscape mode for tables that do not currently fit in 6.5 inches (`#| apa7-width: landscape` on the 20 tables whose natural width is over 6.5 inches, and 10 more that went over 6.5 inches in Open Sans; `tbl-numberedlist` in summarize.qmd is left in portrait because only its quotation column, which wraps, is wide)
  - [x] Add AI acknowledgement to all articles. Done site-wide instead, as a pkgdown footer component (`ai` in `_pkgdown.yml`) on every page.
  - [x] Add `apa7_defaults(font_family = "Open Sans", line_spacing = 1.5)` to `setup` chunk in all articles that do not have it already. Changed to Open Sans, embedded from Google Fonts by a hidden `web-font` chunk (`gdtools::register_gfont()` for width measurement on the build machine, `gdtools::gfontHtmlDependency()` for the page), because Segoe UI is Windows-only and the tables declare no fallback font.
