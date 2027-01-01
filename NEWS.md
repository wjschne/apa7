# apa7 (development version)

## Highlights

This version corrects some results of earlier versions. **If you have
reported tables with any of the following, make them again and compare:**

* `apa_htest()` with a function in the formula (e.g., `log(y) ~ group`), which was ignored
* `apa_contrasts()` with `adjust` (e.g., `adjust = "tukey"`), which did not adjust the *p*-values
* `apa_contrasts()` with `transform`, whose Cohen's *d* was wrong
* `apa_contrasts()` with a numeric `contrast` and `by`, which compared slopes but said that it compared means
* `apa_means()`, `apa_contrasts()`, and `apa_slopes()` for ordinal and multinomial models, whose rows did not say which category of the outcome they were for
* Models pooled after multiple imputation, and Bayesian models, given `vcov`
* Standard errors clustered with a formula (`vcov = ~cluster`), and tests of fixest models clustered with `vcov`
* Lists of models given `vcov`
* Johnson&ndash;Neyman intervals of `apa_slopes()` given `vcov`
* Lists of models that are not nested, or that have different outcomes, samples, or cases
* The marginal *R*^2^ of mixed models, and the *R*^2^ and ICC of beta and beta-binomial mixed models
* Confidence intervals of *&omega;*^2^ and *&epsilon;*^2^
* *p*-values of partial correlations, and of `glm()` models with an estimated dispersion
* Tests of change in lists of models pooled after multiple imputation, and in comparisons of meta-analyses
* Comparisons of `lavaan` models that have different samples or different observed variables
* Degrees of freedom of the *F* tests of three or more nested models
* Notes of one-sided Bayes factor tests, if you gave only the second result
* Correlations of random slopes in `nlme::lme()` models, some of which were missing or mislabeled

What is new:

* `apa_text()` writes a result of a table in a sentence.
* `choose_options()` asks about apa7's settings one at a time, and gives the code that sets them.
* `apa_pairwise()` makes post hoc tables, `apa_agreement()` tables of agreement between raters, and `apa_balance()` tables of covariate balance.
* Models can go side by side, for one outcome or several, and predictors can go under headings.
* `apa_cor()` can compare two or more samples, show correlations within and between groups, or relate two sets of variables, and can show reliabilities.
* Equivalence tests in `apa_htest()`, `apa_parameters()`, and `apa_contrasts()`, and robust tests of trimmed means in `apa_htest()`
* Tables of panel, robust mixed, Firth logistic, conditional logistic, mixed-effects Cox, rms, and weighted (WeightIt) models, and of emmeans and marginaleffects output
* Misspelled arguments and columns give a warning.
* Other packages can make apa7 tables of their own, with notes (`as_apa7_tbl()`).

## Changes that can affect existing tables

### Tests, standard errors, and *p*-values

* `apa_means()`, `apa_contrasts()`, and `apa_slopes()` have a heading for each category of the outcome of ordinal and multinomial models (e.g., `MASS::polr()`, `ordinal::clm()`, and `nnet::multinom()`). **Check tables made from such models.** Before, the categories were not named. Contrasts are within each category, and `p_adjust` adjusts for the contrasts that are shown.

* `apa_contrasts()` with a numeric variable in `contrast` and another in `by` (e.g., `contrast = "hours", by = "group"`) says that it compares slopes. **Check tables made this way.** Before, the note said that the values were differences between means, and the table could have Cohen's *d*.

* `ci` sets the level of the interval in `apa_htest()` tables of `cor.test()` results, and in tables of `mgcv::gam()` models. **Check tables of these made with `ci`.** Before, the values were those of the 95% interval (or of the level given to `cor.test()`).

* `apa_htest()` uses variables computed in its formula, such as `log(y) ~ group` or `y ~ cut(x, 2)`. **Check tables made with such formulas.** Before, the function was ignored without a word, so the table had the test of `y` itself, and `y - x ~ group` gave two tests, one of each variable. Arithmetic with a constant goes in `I()` (e.g., `I(y + 1) ~ group`).

* `apa_contrasts(adjust = )` gives a warning. **Check tables made with it.** It was ignored without a word, so the *p*-values were not adjusted. The argument is `p_adjust`.

* `apa_contrasts()` and `apa_slopes()` with `transform` show ratios for outcomes that are logarithms. **Check the values of *d* in tables of contrasts made this way.** Before, *d* was computed from the ratios instead of the differences, and the ratios were labeled "Difference" or "Slope". The *p*-values were right. Tables of ratios have no *d*. With other transformations (e.g., `sqrt(y)`), `transform = TRUE` gives an error, because differences and slopes cannot be transformed back.

* `vcov = ~cluster` (e.g., `apa_parameters(fit, vcov = ~school)`) gives cluster-robust standard errors for `lm()`, `glm()`, `polr()`, `clm()`, `ivreg()`, zero-inflated, hurdle, multivariate, and rms models. **Check tables made this way.** Before, the formula was ignored, and the table had the ordinary standard errors, although most notes said otherwise. Tables made with `vcov = "vcovCL"`, and those of fixest models, had the right standard errors. Models that cannot use a formula give an error, and quantile regressions, additive models, and generalized estimating equations warn that they ignore `vcov`.

* Coefficients of fixest models clustered with `vcov` are tested with the number of clusters minus 1 as the degrees of freedom. **Check tables made this way.** Before, the residual degrees of freedom were used, so *p* could be much too small. Models fit with clustered standard errors were right.

* The Johnson&ndash;Neyman intervals in notes of `apa_slopes()` use the standard errors of `vcov`, as the table does. **Check notes of tables made with `vcov`.** Before, they used the ordinary standard errors, so they could contradict the table.

* `vcov = list(...)` gives an error. **Check tables of models made this way.** Before, the list was ignored, and the note said that the standard errors were from a covariance matrix.

* Lists of `lm()`, `glm()`, `ivreg()`, fixest, ordinal, `survreg()`, Tobit, `gls()`, zero-inflated, and hurdle models given `vcov` test the change in fit with the same standard errors as the coefficients, with Wald tests. **Check tables of such lists.** Before, the tests were the ordinary ones, and the note did not say so. Notes say when a test does not use `vcov`. `apa_performance_comparison()` has the arguments `vcov` and `vcov_args` for the same tests.

* `se` reaches every test of lists of `rq()` and `gee()` models. Before, tests in columns or chosen with `performance_parameters` used the default standard errors. `apa_performance_comparison()` has the argument `se`, too.

* Generalized linear models (`glm()`) have the *p*-values, tests, and information criteria of `summary()`, `anova()`, and `AIC()`. Logistic and Poisson models were affected only if the outcome was computed in the formula. Before:

  * With an estimated dispersion (Gamma, inverse Gaussian, Gaussian, and quasi families), *p* came from the normal distribution instead of the *t* distribution, so it was too small in small samples (e.g., .06 instead of .08 with *N* = 15).
  * The *F* tests that compare such models (except Gaussian ones) used another estimate of the dispersion, and those of quasi-binomial models were left out.
  * Models whose outcome is computed in the formula (e.g., `status == 2 ~ age` or `cbind(k, 8 - k) ~ age`) could have a wrong or infinite *AIC* and *BIC*, and a wrong likelihood ratio test or none. So could the *AIC* and *BIC* of GAMs, and the *R*^2^ of Gaussian and inverse Gaussian GLMs.
  * `apa_performance_comparison()` gave an error for binomial models of counts.

* Partial correlations in `apa_cor(partial = TRUE)` are tested with degrees of freedom that count the control variables (*N* - 2 - *k*). **Check the *p*-values and stars of such tables.** Before, they were those of `correlation::correlation()`, which (through version 0.8.8) uses *N* - 2, so they were too small. The correlations were right. Partial rank correlations and multilevel correlations keep the tests of the correlation package.

* *p*-values are rounded correctly, with halves rounded up on every platform. Before, they were rounded twice, so about 1 in 20 was off by one in the last digit shown (e.g., .27456 was shown as .28). Stars and bold were right.

* The *F* tests of three or more nested linear models (and GLMs with an estimated dispersion) show the error degrees of freedom that the tests use, those of the largest model, as in `anova()`. **Check the degrees of freedom of comparisons you have reported.** Before, each model's own were shown (e.g., *F*(1, 29) instead of *F*(1, 27)). *F* and *p* were right.

* Likelihood ratio tests of mixed models fit by REML refit them by maximum likelihood when their fixed effects differ, as `anova()` does for lme4 models. Before, they were not refit, which can change *p* noticeably with few clusters (e.g., .04 instead of .03). *AIC* and *BIC* of mixed and `gls()` models are from the refit models as well, and the note says so. Models fit by maximum likelihood are not affected.

* Lists of pooled `lm()` and `glm()` models (`mice`) test one added coefficient with its own pooled degrees of freedom, so the test agrees with the coefficient's *t* test. Before, the formula of `mice::D1()` was used, which is not valid for few imputations: with mice's default of 5, the denominator *df* was always 4. Tests of several coefficients are still those of `mice::D1()`, but are left out, with a warning, when there are too few imputations.

* `apa_performance_comparison()` and lists compare meta-analyses (metafor) with likelihood ratio tests, as metafor's `anova()` does, after refitting by maximum likelihood when needed. The *F* tests it gave before were not valid. The table also has *&tau;*^2^, the heterogeneity explained by the moderators, *AIC*, and *BIC*.

* `apa_performance_comparison(m1, m2)` compares every model when the models are of S4 classes (e.g., `lme4::lmer()`). Before, it showed only the first. Lists of models were right.

* The first model of a list of `lmer()` or `glmer()` models is tested when its outcome is computed in the formula. Before, it had no test.

* `apa_parameters()` gives a warning when `vcov` or `standardize` is given for models pooled after multiple imputation, or `vcov` for Bayesian models. **Check tables made this way**, which have the ordinary standard errors or intervals. Before, the arguments were ignored without a word.

* Notes of `brms` models with several outcomes give the priors of the intercepts. **Correct any such notes from earlier versions**, which said that these priors were flat.

* `apa_parameters()` and `apa_anova()` use Satterthwaite instead of Kenward-Roger degrees of freedom for linear mixed models of more than 2,000 rows, with a message. Kenward-Roger could take many minutes. Use `ci_method = "kenward"` or `ddf = "Kenward-Roger"` to keep it.

### Lists of models that cannot be compared

* `apa_performance_comparison()` shows no changes in fit for `lavaan` models that have different samples or different observed variables, and the note says why and gives each model's *N*. **Remove any such tests from earlier versions of these tables.** Before, such models had a *&chi;*^2^ difference test, which was not valid.

* Lists of mixed, `gls()`, `coxme()`, multivariate, metafor, and pooled models have no test of the change in fit for a model that is not nested with the one before it. **Remove any such tests from earlier versions**, which mean nothing. The note says why the test is missing. Models are nested if the predictors of one can produce those of the other, so a line and a curve (`poly(x, 2)`) are compared.

* Lists of models of different outcomes or samples (e.g., a model for men and one for women) show each model's fit without changes in fit or tests. **Check such lists of mixed, `gls()`, `gam()`, `rq()`, fixest, `plm()`, `ivreg()`, `lm_robust()`, survey-weighted, robust mixed, Firth logistic, multivariate, and pooled models.** Before, they had tests that meant nothing. Most other models gave an error.

* Lists of models fit to different cases, usually because of missing values, do the same, with a warning that says how to compare them. **Check tables of nested models with different numbers of cases.** Before, mixed, `gls()`, `gam()`, `rq()`, fixest, and some other models were compared without a warning. Most others gave an error.

* Lists of models of different kinds, including `glm()` models with different links or distributions, do the same. Before, some had tests that meant nothing, such as a likelihood ratio test of a parametric survival model against a Cox model. Poisson and negative binomial models are still tested against each other.

* `apa_performance_comparison()` leaves out the *&chi;*^2^ difference test of `lavaan` models that have the same degrees of freedom or are not nested (according to lavaan's own check), and the note says why. **Remove any such tests from earlier versions**, which mean nothing (e.g., &Delta;*&chi;*^2^ = &minus;595.10 with 0 *df*). Changes in fit indices are still shown.

* Lists of models without a constant (e.g., `y ~ 0 + x`) say that the first model is tested against a model with no predictors, as do lists of Cox models. Before, the note named a model with only a constant. Models whose test needs a constant (e.g., mixed models) have no test of the first model.

### Effect sizes and fit statistics

* Lists of mixed models and other models show the *R*^2^ of the others, and the marginal and conditional *R*^2^ of the mixed models. Before, the mixed models had no *R*^2^, and the note could say that the *R*^2^ of a linear model was the marginal one.

* The marginal *R*^2^ of mixed models always takes the random effects into account, and the conditional *R*^2^ and ICC are shown when a random-effect variance is near 0. **Check the marginal *R*^2^ of mixed models whose tables had no conditional *R*^2^.** Before, if one of several variances was near 0, or a correlation of random effects was 1 or &minus;1, the marginal *R*^2^ was too large. This could also happen when the outcome had small units: for a model of `lme4::sleepstudy`, it was .28 with reaction times in milliseconds, but .58 in seconds. Coefficients and tests were right.

* apa7 requires insight 1.8.0 or later. **Make tables of the *R*^2^ and ICC of beta and beta-binomial mixed models again** if they were made with an earlier version of insight, which gave values that were much too high (e.g., an ICC of .74 instead of .39).

* `apa_performance_comparison()` leaves the adjusted *R*^2^, *AICc*, and *BIC* of survey-weighted models blank when they are compared with models of other kinds, because survey-weighted models have no likelihood.

* Confidence intervals of *&omega;*^2^ and *&epsilon;*^2^ in `apa_anova()` and one-way `apa_htest()` tables are computed from the observed *F* (Steiger, 2004). **Replace any such intervals from earlier versions**, which came from effectsize and were too low. In repeated-measures designs, *&omega;*^2^ no longer has an interval. The effect sizes, and the intervals of *&eta;*^2^, have not changed.

* `apa_anova(partial = FALSE)` leaves out the confidence intervals of effect sizes, with a warning, in designs with more than one effect or with repeated measures. They were too wide. The effect sizes were right.

* Tjur's *R*^2^ of logistic regressions, and the *R*^2^ of Gaussian `glm()` models, use case weights. Before, the weights were ignored.

* *BIC* and *AICc* of Cox models use the number of events as the sample size, as `BIC()` does. *AIC* and *BIC* of a single `gls()` model fit by REML are from its restricted likelihood, as in `AIC()`.

* `apa_htest()` notes of Bayes factors state the right alternative hypothesis if you give only the second result of a one-sided or interval test (e.g., `bf[2]`). Before, the note stated the opposite. **Check tables** of these results.

* `apa_htest()` notes of Bayes factors say which test has which hypothesis, prior, or null value if they differ, and name the sampling plan of contingency tables. Before, the note named a Dirichlet prior for every plan, and called every interval alternative one-sided.

* `apa_flextable(row_title_column = )` shows the heading of a group with only one row. Before, the heading was left out, so the group's name was not in the table.

* `apa_htest()` tables of Bayes factors are the same each time, without `set.seed()`. Their last digit can differ from before.

* `apa_htest()` tables of one-sample and paired Bayes factor *t* tests measure *&delta;* from `mu`. Before, it was measured from 0, so it was wrong unless `mu` was 0. Inverted Bayes factors (e.g., `1 / ttestBF(x, y)`) are labeled BF~01~ and show the effect's posterior. Before, they were labeled BF~10~, with an effect of 0. The Bayes factors were right.

* Tables of Bayesian models have only coefficients and thresholds. Before, some ordinal and `rstanarm` models had repeated or extra rows. Covariances of random effects (`random_scale = "variance"`) are medians of their posterior draws, with credible intervals.

### Formatting

* Labels are shown exactly as you give them (e.g., `labels = c(x = "pH")`) in tables of coefficients. Before, `apa_flextable()` and lists of models could change them (e.g., to "PH").

* Tables of `clmm()` models write thresholds as those of other ordinal models do ("1 | 2").

* `apa_format_columns()` and `apa_flextable()` keep a *df* column beside *t* if the degrees of freedom differ between rows. **Check tables made from results with different degrees of freedom** (e.g., Satterthwaite's). Before, the header showed the largest.

* `apa_descriptives()` marks thousands with commas, as do the values of moderators in `apa_means()`, `apa_contrasts()`, and `apa_slopes()`. Before, `apa_descriptives()` marked them with spaces.

* Rows under row titles in `apa_flextable()` are left-aligned whatever the name of the first column.

* In PDF documents, tables without captions no longer use up a table number, and a caret in a cell no longer starts a new line.

* **Tables that are too wide for the page no longer break numbers over two lines in Word.** Columns of words give up their width first, and confidence intervals break only when nothing else fits. Tables with room to spare are unchanged.

* Numbers and confidence intervals also stay on one line in HTML. A table too wide for the page scrolls.

* In Word, a table that fits on a page is no longer split over two, and its note is on the same page. Taller tables keep each heading with the row below it.

* In PDF and Typst documents, a table that fits on a page is no longer split over two, and its note stays with the last rows. (apaquarto decides where PDF tables start, so there only the note is kept.) In PDF tables with notes, headings stay with the row below them, as they did in tables without notes.

* Tables are as wide as the text in Quarto's own `pdf` and `typst` formats, whose margins are wider than 1 inch. Before, they stuck out into the right margin. To keep the old width, use `apa7_defaults(page_width = 6.5)`.

* Code (e.g., `` `mean()` ``) and backslashes in cells no longer stop PDF documents from rendering.

* Notes have room above them in Typst. Before, they touched the line above.

* PDF and Typst tables look the same with the next version of flextable (0.10.6) as with the current one, and it does not print warnings about settings for Word in the document.

* A table that is taller than a page and has a caption gives a warning in Quarto's `typst` format, which prints the rows that do not fit on top of each other. The warning says what to add to the document to prevent this.

* Significance stars stay on one line in the correlation tables of Word documents. Crowded correlation tables have less space between their columns.

* Numbers and intervals stay on one line, and centered, in columns that are made narrower with `flextable::width()` after `apa_flextable()`.

* In tables of one row without a label, such as the fit of one model, the first number is centered below its heading.

* Superscripts and subscripts of tables in Typst documents have the right size. Before, they were too small to read.

* Tables in apaquarto's journal mode have the size of the text (10 points instead of 12). Use `apa7_defaults(font_size = )` to change it.

* Short expressions in tables, such as "(*n* = 23)" and "Model 1", stay on one line.

* Notes that compare mixed models define the marginal *R*^2^.

* Row labels that take two lines keep their indent, and headings within a table go across it instead of wrapping in the first column. In PDF and Typst documents, too, a heading is no longer the last row on a page.

* Columns are wide enough for the longest word of the heading over them, and the stars in `apa_cor()` for "***", whatever the length of the names. When a table does not fit its width, its columns are closer together, and if that is not enough, a warning says so.

* In PDF documents, the height of rows follows `font_size` and `line_spacing`.

* Columns of long text in tables that you make with `apa_flextable()` are left-aligned instead of centered.

* A limit in scientific notation no longer leaves gaps in the other confidence intervals of its column.

* Tables in PDF documents are as wide as `table_width` says. Before, crowded tables ran past the right margin.

* Statistics such as *R*^2^ and the ICC keep their decimals when every value in the column is 0 or 1 (".00" instead of "0").

* `apa7_defaults(number_formatter = )` and `apa7_defaults(trim_leading_zero = )` change the numbers in tables, as documented. **Check tables made after setting either one.** Before, they changed only a few values.

* Levels of confidence that are not whole percentages are not rounded in headers (e.g., "97.5% CI" instead of "98% CI").

* `p2stars()` and `add_star_column()` give the right stars for *p*-values that are text. Before, most got three stars.

* `add_star_column()` puts each star column next to its own column, whatever the order of selection, and leaves empty cells empty with `merge = TRUE`. Its `star` argument has an effect.

* `apa_p()` keeps the bound of text such as `"<.05"`, which it changed to <.001, and returns `NA` for a missing value with `inline = TRUE`. `apa_p_star_note()` shows thresholds below .001, which it showed as 0.

* `str_wrap_equal()`, and `hanging_indent(wrap_equal_width = TRUE)`, find the line breaks that make lines most equal in width, so some lines break in different places. Lines also break after dashes between words. The new argument `break_after` chooses the characters that lines can break after, and `hanging_indent(whitespace_only = TRUE)` breaks lines only at spaces. Empty text no longer gives an error, and web addresses are not broken.

* Exponentiated coefficients (e.g., odds ratios) and their confidence intervals are in scientific notation only if they are 1,000 or more or would round to 0.00. Before, it was from 100 up and 0.0095 down, so that an interval could be "[0.34, 2.92&times;10^2^]" instead of "[0.34, 292.40]".

* `align_chr()` lines up whole numbers with decimals (e.g., "10" and "11.5"), and its `center` can be any text. `sci_md()` writes negative numbers by the same rules as positive ones, and 0 and infinite values without a power of 10.

* `add_break_columns()` can be used more than once on a table, `separate_star_column()` accepts several columns, and `matrix_display()` makes valid LaTeX with `include_names = FALSE`.

### Notes

* The note of `apa_cor()` says when *p*-values are one-sided.

* Notes of `apa_means()` say when `transform` changed the means, and how. Notes of `apa_contrasts()` and `apa_slopes()` say when it changed them to other units.

* Notes of `apa_htest()` give *N*, the number of cases (or complete pairs) tested. If the tests have different numbers, the note gives the range (e.g., "*n* = 29&ndash;32 for each test").

* Notes of `apa_cor()`, `apa_loadings()`, and `apa_factor_cor()` give the sample size (e.g., "*N* = 700.", or "*n* = 687–700 for each correlation." when some values are missing).

* Notes of mixed models and robust regressions say when `vcov` changed the standard errors. **Notes of Cox, conditional logistic, multinomial, beta, and Tobit regressions no longer say that standard errors are robust when they are not.** These models ignore values such as `vcov = "HC1"`, with a warning.

* `apa_performance()` labels the test of moderators *F*~M~ when a meta-regression has *t* tests (e.g., `test = "knha"`). Before, it was labeled *Q*~M~. The values are the same.

* Notes of lists of meta-analyses describe every model. **Check notes of lists of meta-analyses with different studies.** Before, they described only the first, and defined a test and stars that the table did not have.

* Notes of `apa_means()`, `apa_contrasts()`, and `apa_slopes()` name the transformation of the outcome (e.g., "Income (log)" for `log(income)`). Before, they named only the variable, as if the values were in its units.

* Notes of `apa_means()`, `apa_contrasts()`, and `apa_slopes()` say which standard errors `vcov` gave.

* Notes of `apa_balance()` for matched samples give the calipers and the number of cases of the treated group (or of the control group, if the effect in the untreated is estimated) that have no match.

* Notes of `apa_reliability(flag = )` explain bold values only when there are some.

* After an oblique rotation, the row of `apa_loadings(variance = TRUE)` with the variance of each factor is named "Variance explained", and the note says how it is computed. Before, it was named "Sum of squared loadings", which it is not when factors are correlated. The values are the same, except those of lavaan models with cross-loadings.

* Notes of `apa_contrasts()` say whether confidence intervals are adjusted for multiple comparisons, and how.

* Notes of `apa_anova(type = 3)` say when factors have contrasts that do not sum to zero (e.g., R's default), because the tests of effects in interactions then have another meaning.

* Notes of Bayesian models name probit, ordinal, and beta regressions correctly, say which model has which priors, and say when a `brms` model has predictors that are not shown.

* Notes of mediation tables give the values of the covariates that effects are for. Notes of models made with `mice::as.mira()` no longer say that mice imputed the missing values.

## New table functions

* `apa_agreement()` makes tables of agreement between raters: Cohen's kappa (with weights for ordered categories), Fleiss' kappa, and intraclass correlations, with confidence intervals.

* `apa_balance()` shows how similar groups are on their covariates before and after weighting (`WeightIt::weightit()`) or matching (`MatchIt::matchit()`): means and standardized mean differences from `cobalt::bal.tab()`, and, with `statistics`, variance ratios and Kolmogorov–Smirnov statistics. The note names the method and the estimand and gives effective sample sizes. Groups are named by the levels of the treatment, or by `group_names`.

* `apa_pairwise()` compares every pair of independent groups (`y ~ group`) or of conditions measured in the same blocks (`y ~ condition | id`), for one outcome or several. *p*-values are adjusted within each outcome (`p_adjust`, Hochberg's method by default), and each pair has an effect size with its confidence interval. `test` chooses *t* tests (`"t"`, the default), Wilcoxon tests (`"wilcoxon"`), Dunn's tests (`"dunn"`), or robust tests of trimmed means (`"yuen"`).

* `as_apa7_tbl()` makes an apa7 table from any data frame, so that it is rendered automatically in Quarto and R Markdown documents. Its `note` is what `apa_note()` returns. It is for packages with `apa_parameters()` methods for their own models. The arguments of such methods do not give the warning about unknown arguments.

## New options for tables

### Regression and other models

* `"Std_Coefficient_CI"` in `predictor_parameters` shows the confidence interval of the standardized coefficient (*&beta;*), for the models that have `"Std_Coefficient"`.

* `apa_parameters(models = "columns")` puts the models of a list side by side, each under a column spanner, with the fit statistics and tests of change in rows below. By default, standardized coefficients and *t* or *z* are left out for room. Models stay in rows by default.

* `apa_parameters()` takes a list of lists of models for several models of each outcome, such as `list(Reading = list(r1, r2), Math = list(m1, m2))`. Models are compared only with those of the same outcome.

* `apa_parameters(predictor_headings = )` puts predictors under headings, e.g., `list(Controls = c("age", "sex"), "Level 2" = "team_size")`.

* `apa_parameters(outcomes = "columns")` shows the regressions of a `lavaan` path model with predictors in rows and outcomes in columns, and the *R*^2^ of each outcome below.

* `apa_parameters(component = )` chooses the kinds of parameters of a `lavaan` model to show, e.g., `"defined"` for only the indirect and total effects of a mediation model. Before, it was ignored without a word.

* `"Coefficient_SE"` in `predictor_parameters` puts the estimate and its standard error in one cell, e.g., 0.06 (0.01), and `"Coefficient_CI"` the estimate and its confidence interval, e.g., 0.82 [0.57, 1.07].

* `apa_performance_comparison()` takes a named list of lists of models and shows each sequence under a heading. `compare_with` chooses the model that each is compared with: the previous one (default), the first one, or, by name, any earlier one.

* `apa_loadings()` shows the loadings of the groups of a multiple-group `lavaan` model side by side. Before, these models gave an error.

* `apa_means(letters = TRUE)` marks which means differ with superscript letters: means that do not share a letter differ at *p* &le; .05, adjusted for multiple comparisons with `p_adjust`. `letters_alpha` sets another significance level.

### Correlations and descriptive statistics

* `apa_cor()` has new layouts: two sets of variables, one in columns and one in rows (`columns`), with confidence intervals if `show_ci = TRUE`; several samples, such as studies, in one table (a named list: two share a matrix, one in each triangle, and three or more each have their own under a heading); and correlations within and between groups (`by`), with both *SD*s and the intraclass correlation. `ci` sets the confidence level.

* `apa_cor(reliability = )` shows reliabilities in parentheses on the diagonal, from a named vector or an `apa_reliability()` table.

* `apa_clusters(order_by = )` puts clusters in order of their means on a variable, or of their size. Use it with `cluster_names`, because the numbers of clusters are arbitrary: the names could switch when the data or the random seed changed.

* `apa_descriptives()` takes two grouping variables (e.g., `by = c(condition, gender)`), for the *M* (*SD*) of each cell of a factorial design. Each group of the first variable has a heading over the groups of the second, and `total = "all"` adds the totals of both variables.

* `apa_descriptives(summary_functions = )` shows each statistic in its own column (e.g., `c("n", "M", "SD", "Range")`), and `reliability` adds a column of reliabilities.

### Tests

* `apa_contrasts()` takes a list of models, one for each of several outcomes (e.g., `apa_contrasts(list(Speed = fit1, Accuracy = fit2), contrast = "group")`). Each outcome is a heading over its contrasts, or a row if there is one contrast. `contrasts = "columns"` puts the contrasts side by side.

* `apa_means()` and `apa_slopes()` take a list of models, too (e.g., `apa_means(list(Speed = fit1, Accuracy = fit2), by = "group")`). Each outcome is a heading over its rows, and `outcomes = "columns"` puts the outcomes side by side.

* `apa_htest()` runs the same tests in several studies. Give it a named list of data frames (e.g., `apa_htest(list("Study 1" = d1, "Study 2" = d2), trust + warmth ~ condition)`, or `split(d, d$study)`). Each study is a heading over its tests, or a row if there is one outcome, and the note gives the sample size of each study.

* `apa_htest()` runs robust tests of trimmed means from WRS2: `test = "yuen"` for two groups or paired variables, `"t1way"` for several groups, and `"rmanova"` for repeated measures. `trim` sets the trimming (.2 by default). The effect size is the explanatory measure *&xi;* or, with `effect_size = "akp"`, the robust standardized difference *d*~R~.

* `equivalence` in `apa_htest()`, `apa_parameters()`, and `apa_contrasts()` tests whether a difference, correlation, or coefficient is too small to matter, with two one-sided tests (e.g., `apa_htest(d, anxiety ~ group, equivalence = 2)`). Bounds can be asymmetric, differ by outcome or predictor, or be in standard deviations (`equivalence_units = "sd"`, not in `apa_parameters()`). In `apa_htest()`, it works with *t* tests and Pearson correlations, and in `apa_parameters()`, with `lm()`, `glm()`, `glm.nb()`, `lmer()`, and `glmer()` models.

## Statistics in running text

* `apa_text()` writes one result of a table as APA-style text for a sentence, with the numbers and rounding of the table (e.g., `apa_text(tbl, "wt")` gives a coefficient with its interval and "*t*(26) = &minus;4.15, *p* < .001"). Results are found by variable name or label, after the name of the model or test when a table has several (e.g., `c("Model 2", "wt")`), and `statistics` chooses what to report. When the table shows ratios (e.g., odds ratios), the text gives the ratio and its interval. It reads tables of most regression models, Bayesian ones included, alone or in lists, and those of `apa_performance()`, `apa_performance_comparison()`, `apa_anova()`, `apa_htest()`, `apa_cor()`, `apa_means()`, `apa_contrasts()`, `apa_slopes()`, `apa_pairwise()`, `apa_chisq()`, and `apa_agreement()`. The help page lists the models. Other tables give an error. It also reads tables of `apa_reliability()` and `apa_loadings()`, and the fit of `lavaan` models.

## New models

Each has a note that says how the model was fit and tested, and most can be compared in lists and with `apa_performance_comparison()`. The help pages of `apa_parameters()` and `apa_performance()` give the details.

* Robust linear mixed models (`robustlmm::rlmer()`), with robust Satterthwaite degrees of freedom. `ci_method = "wald"` is faster for large data sets.

* Firth logistic regressions (`logistf::logistf()`), with the model's own penalized likelihood ratio tests and profile likelihood intervals.

* Models weighted for covariate balance by WeightIt (`lm_weightit()`, `glm_weightit()`, `ordinal_weightit()`, `multinom_weightit()`, and `coxph_weightit()`). `covariates = FALSE` shows only the constant and the terms with the treatment. Before, `lm_weightit()` and `glm_weightit()` models got the table of `glm()` models, with a warning.

* Mixed models pooled after multiple imputation (`mice`), from `lme4::lmer()` and `lme4::glmer()`.

* Panel regressions (`plm::plm()`), with robust standard errors chosen with `vcov` and `vcov_args`.

* Generalized estimating equations fit with `gee::gee()`, with robust standard errors, or gee's model-based ones with `se = "naive"`. Before, they got the table of `glm()` models, with a warning and the model-based standard errors.

* Conditional logistic regressions (`survival::clogit()`), mixed-effects Cox models (`coxme::coxme()`), and Cox models with `frailty()` or `ridge()` terms. Before, models with a frailty got the table of Cox models, with a warning and an empty row.

* Regressions fit with rms: `ols()`, `lrm()`, `orm()`, and `psm()`. All but `psm()` models are refit with the function whose table apa7 makes, which gives the same estimates. Penalized models and terms such as `rcs()` give an error.

* Robust generalized linear models (`robustbase::glmrob()`), compared with robust Wald tests. They have no likelihood, so `apa_performance()` gives an error. Before, they got the table of `glm()` models, with a warning.

* Output of the marginaleffects package: `slopes()` in `apa_slopes()`, `comparisons()` and `hypotheses()` in `apa_contrasts()`, and `predictions()` in `apa_means()`, with their averaged versions. Models with variable names that are not syntactic give an error, because marginaleffects computes wrong standard errors for them.

* Output of the emmeans package: `emmeans()` in `apa_means()`, and `pairs()` and `contrast()` in `apa_contrasts()`, with the scale, confidence level, and adjustment chosen in emmeans.

* `apa_performance()` supports `brms` models with several outcomes.

## Table notes and citations

* `apa_flextable(add_note = )` and `apa_note(add = )` add your own sentences to the automatic note (e.g., `add_note = "Age is centered at its mean."`). They go before the definitions of abbreviations and the meaning of stars, as in APA style. (Text in `note` replaces the automatic note, as before.)

* `apa_note(exclude = )` leaves parts out of a note: the sample size (`"n"`), `"abbreviations"`, the meaning of stars and bold (`"probability"`), `"methods"`, or `"citations"`. `apa7_defaults(note_exclude = )` leaves them out of every note. `citations = "none"` also leaves out citations. Notes are complete by default.

* `apa_note()` works with `apa_performance_comparison()` tables of every kind of model. Before, it gave an error except for `lavaan` models. `apa_performance_comparison()` has the argument `labels` for the variables that its note names.

* Notes of `apa_means()`, `apa_contrasts()`, and `apa_slopes()` give the sample size, except for emmeans output, which does not include it.

## Settings

* Restoring the values that `apa7_defaults()` returns lets the document set the font size and widths again, if they were not set before.

* `choose_options()` asks about the main settings of `apa7_defaults()` in the console, shows their effect on a sample table, and gives the code that sets what you chose. It changes no files.

* `apa7_defaults(ci = )` sets the confidence level of intervals in every table (e.g., `ci = .99`). `ci` in a function still wins. Intervals computed before apa7 has them (e.g., in metafor and logistf models) keep their level.

* `apa7_settings()` lists every setting, its value, its default, and whether it is changed.

* `column_format()` has an `accuracy` property, for a column with its own number of decimals (e.g., `my_formats$SE@accuracy <- .0001`). It also works without a `header` or a `formatter`.

## Other improvements and bug fixes

* `apa_parameters()` warns if a standardized `lavaan` table shows only unstandardized estimates with the standard errors or tests of the standardized ones.

* `apa_parameters(bolded = )` no longer puts "NA" around estimates that have no *p*-value, such as thresholds and fixed parameters.

* `apa_htest()` with Bayes factors uses `labels`, warns about arguments that it ignores (e.g., `mu`), checks `ci`, keeps the names of a list in which only some tests have names, and shows extremely large and small Bayes factors instead of Inf and 0.00.

* Arguments that do not exist give a warning, with a suggestion: `apa_parameters(fit, stars = TRUE)` asks if you meant `starred`. So do unknown names of columns and fit statistics. Before, most table functions ignored them. `apa_performance_comparison()` names an argument that it does not have in an error.

* `check_apaquarto()` says whether a project has the latest version of the apaquarto extension.

* `apa_flextable()` and `apa_style()` are faster, most of all on computers where programs are slow to start.

* New articles: "Post Hoc Comparisons", "Agreement Between Raters", "Propensity Scores", "Statistics in Running Text", "A Guide for AI Assistants", which can be given to an assistant that writes apa7 code, and others on marginaleffects and on more kinds of regression.

### Tables that gave an error

* `apa_parameters()` works for `rstanarm` models with flat priors (`prior = NULL`) for several coefficients.

* `df` and `df_error` columns can be in the same `apa_flextable()` table. Other columns that would have the same header are named in the error.

* `apa_reliability()` gives a clear error that names the items if everyone gave the same answer to them.

* `apa_means()`, `apa_contrasts()`, and `apa_slopes()` give an error for a model with several outcomes (e.g., `lm(cbind(y1, y2) ~ g)`), which says to give a list of models instead. Before, rows were repeated without the name of the outcome.

* Word opens documents made with Quarto that have tables with captions. Before, it said that the file was corrupted. (Tables made with flextable alone still have this problem.)

* Tables with links can be used in Word documents. Before, Word said that the file was corrupted.

* Tables with confidence intervals can be rendered in PDF documents made with xelatex or lualatex (e.g., Quarto's `pdf` format). Before, the document stopped with an error, or an interval could disappear.

* Tables with several columns of confidence intervals (e.g., of groups side by side) can be displayed.

* Models with only a constant or without predictors work: `ivreg()`, Cox, ordinal, and, in `apa_performance()` and lists, `betareg()` models.

* Models with a redundant predictor (e.g., the same variable in two units) work, without that predictor: `lm()`, `glm()`, `glm.nb()`, `ivreg()`, `clm()`, and `tobit()`.

* Lists of models that are not nested are shown without that test. Before, lists of `lm()`, `glm()`, and most other models gave an error.

* `gls()` models that were fit in a function work, with their tests. If their data no longer exist, a message says that the tests need them.

* `survreg()` models of left- or interval-censored outcomes work in `apa_performance()` and in lists, without a concordance index.

* `apa_means()` and `apa_slopes()` work with a numeric variable that the formula makes a factor (e.g., `factor(cyl)`), and show each of its levels.

* `apa_htest()` and `apa_pairwise()` name the outcome, and any group with one value, when a test cannot be run. Before, they gave only the message of the test (e.g., "data are essentially constant").

* `apa_cor(summary_functions = "Range")` shows the minimum and maximum, and `keep_empty_star_columns = FALSE` works when several columns have no stars. `"Quantile"`, which never worked, is no longer listed.

* Models pooled after multiple imputation (`mice`) can be in a list with other models (e.g., to compare results with and without imputation). `apa_means()`, `apa_contrasts()`, and `apa_slopes()` explain how to make their tables of these models.

### Tables that were incomplete or mislabeled

* A label is used only for its own variable. Before, the label of `Age` was also inserted in the name of a variable such as `Age at entry`.

* Text in tables that starts like a markdown list, quotation, or heading (e.g., "> 65", "+", or "(a) Low") is shown as it is.

* `apa_flextable()` shows infinite values and whole numbers above 2,147,483,647. Before, their cells were empty.

* `apa_contrasts()` names contrasts that are not between two levels (e.g., `comparison = "poly"`). Before, their labels were blank.

* `apa_htest()` tables of the second result of a Bayes factor *t* test with an interval have the estimate and its interval when `mu` is not 0. Before, they were blank.

* Variable names with a caret that is not before a number (e.g., `Income^a^`) no longer show an internal placeholder.

* Headers of columns in `no_format_columns` no longer show code such as "{p}% CI", and headers with `latex_headers = TRUE` keep their backslashes (e.g., `$\beta$`).

* Tables of `nlme::lme()` models show every correlation of the random effects. **Check tables of models with random slopes.** Before, correlations between slopes were left out, and without a random intercept, the correlation of two slopes was labeled as one with the constant (#3).

* With `models = "columns"`, the predictors of a model without random effects (e.g., `lm()`) are in the same rows as those of a mixed model beside it. Before, they were in rows of their own (#4).

* In lists that start with a model without headings (e.g., `lm()`), the rows of later models are indented under their headings (e.g., "Fixed effects"), and their labels are as in tables of one model (e.g., "s(Wt)"). Before, they lost their indents, and some labels were changed (e.g., to "S (Wt)").

* `apa_descriptives()` shows a dash, which the note explains, for the standard deviation of a group with one value. Before, it was "NA". It also shows a group named "Total", which was left out when there was a column for the whole sample.

* Tables of `brms` models name factor levels, computed terms, smooth terms, and monotonic effects as in the data (e.g., "Group&ndash;10%" instead of "Group10%"), and the outcome of each coefficient of models with several outcomes. Tables of `mice::pool()` objects name levels with a colon correctly.

* `ci` must be one number in `apa_parameters()`. Before, two numbers removed the interval from the table without a word.

* `apa_slopes()` shows the values of the predictor when its slope is estimated at several of them (e.g., the slope of a quadratic curve, with `trend = "x", by = "x = c(1, 5, 10)"`). Before, every row had only the predictor's name, and the note called each an average slope.

* `apa_slopes()` gives an error for a `trend` that is not in the model or is categorical. Before, it showed a slope of 0, or differences between groups without their names.

* `apa_cor()` says which variables it leaves out because they are not numeric.

* `apa_cor()` no longer has an empty second row of headers when a name has an underscore.

* `apa_performance_comparison(starred = "p")` shows the significant *p*-values, which were blank.

* Lists in which two models have the same name give an error that asks for different names. Before, both were under one heading, without their *R*^2^.

* Lists warn when a test of the change in fit is left out because it gave an error, and show the error. Tests of `ivreg()` and pooled models are no longer missing when an interaction is named in a different order (e.g., `x:z` and `z:x`).

* Lists of one model, and `apa_performance_comparison()` of one model, show the marginal *R*^2^ of mixed models and the pseudo-*R*^2^ of other models, which were missing or not labeled as such.

* Lists of Bayesian models show `"ELPD_diff"` for the first model, too, and additive models can show confidence intervals (`"CI"`) of the parametric terms.

* Lists of pooled `glm()` models in columns have no empty *R*^2^ columns, and `apa_performance()` of a list of meta-analyses has one column for each test, whatever the degrees of freedom.

* Factor levels that contain a colon (e.g., "No: other") are shown as levels, not as interactions. `apa_cor(include_factors = TRUE)` names the indicators of factors by their variables and levels.

* `apa_flextable()` puts an outer column spanner over all of its inner spanners in tables with three rows of headers.

### Notes and warnings

* `apa_parameters()` gives an error if `ci` is not the level of a meta-analysis, which is set when the model is fit. Before, `ci` was ignored.

* `apa_parameters()` gives a warning about `"B"` and `"beta"` in `predictor_parameters` (the names are `"Coefficient"` and `"Std_Coefficient"`), and if the model has none of the columns.

* `digits` in `apa_means()`, `apa_contrasts()`, and `apa_slopes()` gives a warning that says what to use instead. Before, it was ignored.

* Notes of lists of models define the statistics of `performance_parameters = "all"`.

* `apa_htest()` and `apa_pairwise()` no longer warn that `'y'` could be a grouping variable when the second group has only two different values. The results were right.

* Notes of Bayesian models define only what the table shows, name approximations of the posterior distribution (e.g., `algorithm = "meanfield"`) instead of chains, say that the prior of the constant is for centered predictors, and say when smooth terms are not shown. Notes of lists say which Bayesian or pooled model each sentence is about.

* Notes of lists define only the statistics, tests, and stars that the table shows, say when a model has no test, and give the sample size of pooled models, and that of lists with a robust regression only once. The note of `apa_cor(bold_significant = TRUE)` mentions bold only if a correlation is bold.

* Unneeded warnings are gone from tables of hurdle models, Cox models (when the survey package is loaded, or in a list of one), and lists of fixest models without a residual *SD*.

# apa7 0.4.0 _2026-12-21_

## Changes that can affect existing tables

* `apa_anova()` notes give the sample size, after the sentences about the method: "*N* = 32." for linear models and `aov()` fits, and the observations and subjects or clusters for repeated-measures and mixed models (e.g., "*N* = 48 observations (Id: 16 clusters)." for an afex ANOVA, which counts each subject's mean in each cell, or "*N* = 180 observations (Subject: 18 clusters)." for `lme4::lmer()` and `afex::mixed()` models). ANOVA tables passed directly (from `anova()` or `car::Anova()`) have no data, so their notes still give no *N*.

* Likelihood ratio tests that compare parametric survival models (`survival::survreg()`) with a normal or log-normal distribution, in lists of models and in `apa_performance_comparison()`, come from the models' log-likelihoods. Before, performance compared them as if they were linear models, by their residuals, which gave the wrong *&chi;*^2^ (Weibull and other models were not affected).

* Transformed predictors (`log()`, `log1p()`, `log2()`, `log10()`, `sqrt()`, and `exp()`) are labeled as the variable with its transform in parentheses, e.g., "Horsepower (log)" for `log(hp)` with `labels = c(hp = "Horsepower")`, in coefficient and ANOVA tables. Before, they were formatted like factor levels ("Hp–Log") in coefficient tables and as "Log (hp)" in ANOVA tables. A label named for the whole term (e.g., `labels = c("log(hp)" = "Log horsepower")`) now replaces it.
* Lists of quantile regressions (`quantreg::rq`) are compared with Wald *F* tests of the added coefficients (`quantreg::anova.rq()`, with the table's kind of standard errors): a starred *F* row for each model in `apa_parameters()` (the first model tested against a model with only a constant), and *F*, *df*, and *p* columns in `apa_performance_comparison()`. Before, they were compared by *R*^1^ and *AIC* only; to show only these, use `performance_parameters = c("R1", "AIC")` in `apa_parameters()` or `metrics = c("R1", "AIC")` in `apa_performance_comparison()`. Lists of models with several quantiles (`rqs`) give a clear error instead of an internal one.
* `apa_anova()` of survey-weighted GLMs and ordinal regressions (`survey::svyglm()`, `survey::svyolr()`) tests each term with a design-based Wald *F* test, and `apa_parameters()` of survey-weighted Cox models (`survey::svycoxph()`) gives design-based standard errors and a note that describes the design (see "New models"). Before, these models got the tables of `lm` and `coxph` models, with a warning, whose tests ignored the design.
* Variable names are formatted in sentence case, and names that are already written for display keep their case. Code-like names (snake_case, dot.case, camelCase, and PascalCase) are split into words with only the first capitalized: `reading_comp` and `ReadingComp` become "Reading comp" (before, "Reading Comp"), and `Sepal.Width` becomes "Sepal width". Words in capitals are kept (`SAT_V` gives "SAT V"), and letters and digits stay together (`x1` gives "X1", not "X 1"). Names with spaces keep their case apart from a capital first letter: "Reading comprehension" and "Weight (1000 lbs)" are no longer changed to "Reading Comprehension" and "Weight (1000 Lbs)". This applies to every table that formats variable names (e.g., `apa_parameters()`, `apa_descriptives()`, `apa_chisq()`, `apa_htest()`, `apa_loadings()`, `apa_means()`, and their notes). Use `format_variable_names = FALSE` or rename the variables to choose other labels.
* `apa_cor()` gains `format_variable_names = TRUE`, as in the other table functions, so code-like column names are formatted (e.g., `reading_comp` becomes "Reading comp"). Column names that are already written for display are shown as before. Use `format_variable_names = FALSE` to show every name as it is.
* `apa_reliability()` (item and scale names), `apa_loadings()` and `apa_factor_cor()` for `lavaan` models, and the parameter tables and notes of `lavaan` models format variable names like the other tables (sentence case for code-like names). Before, they only replaced underscores with spaces and capitalized the first letter, so `selfEsteem` stayed "SelfEsteem" (now "Self esteem") and `self.esteem` stayed "Self.esteem". Item codes such as A1 and names written for display are unchanged. Use `format_variable_names = FALSE` or `labels` to choose the names.
* The constant's standardized coefficient (*&beta;*) is left blank in `apa_parameters()` tables of linear, generalized linear, and multivariate models, and in lists of them. It is 0 by construction (its column of the model matrix has an *SD* of 0), and the ".00" shown before read as an estimate.
* `apa_htest()` gains `format_variable_names = TRUE`, as in the other table functions. Use `format_variable_names = FALSE` to show variable names without labels exactly as they are. Before, names were always formatted.
* `apa_collinearity(flag = )` judges terms with more than 1 *df* (e.g., factors with three or more levels) by *GVIF*^1/*df*^, which is on the scale of the *VIF* of a 1-*df* term, as `performance::check_collinearity()` does since performance 0.20.0. Before, it compared their raw generalized *VIF*s with the cutoff, so a factor could be bolded only because it has several coefficients (e.g., in `lm(mpg ~ factor(cyl) + disp + hp + wt, mtcars)`, Cyl's generalized *VIF* of 8.99 was bolded with `flag = 5`, though 8.99^1/2^ = 3.00). The note says so when the table has such terms. The values shown do not change. The interaction sentence of the note uses the same scale. To bold by the raw values, bold the cells yourself (e.g., with `flextable::bold()`).

## New table functions

* `apa_htest()` runs Fisher's exact tests (`test = "fisher"`, with `y ~ group` as for chi-square tests) and McNemar's tests of paired categorical variables (`test = "mcnemar"`, with `Pair(before, after) ~ 1`). Fisher's exact tests show *N*, *p*, and Cramér's *V* (or `"phi"`, or `"oddsratio"` for 2 × 2 tables, from `effectsize::oddsratio()`); McNemar's tests show the number of pairs, *&chi;*^2^, *df*, *p*, and Cohen's *g* (`effectsize::cohens_g()`). Results of `stats::fisher.test()` and `mcnemar.test()` can be given too (without an effect size), and both kinds stack with other tests in one table. Whole odds ratios keep their decimals (2.00).

* `apa_htest()` compares two or more groups with one-way analyses of variance (`test = "oneway"`, Welch's *F* test unless `var_equal = TRUE`) and Kruskal–Wallis tests (`test = "kruskal"`), and two or more repeated conditions with Friedman tests (`test = "friedman"`, with the formula `y ~ condition | id`, as in `stats::friedman.test()`). Each group or condition gets its descriptive statistics (*M* and *SD*, or *Mdn*), and the effect sizes come from effectsize: *&eta;*^2^ (or `"omega_squared"` or `"epsilon_squared"`; `apa_anova()`'s `"eta"`, `"omega"`, and `"epsilon"` work too) from *F* and its degrees of freedom, rank *&epsilon;*^2^ (or `"rank_eta_squared"`), and Kendall's *W*. Results of `stats::oneway.test()`, `kruskal.test()`, and `friedman.test()` can be given too (with an effect size for `oneway.test()` only), and all three kinds stack with other tests in one table. `apa_note()` names the tests and says when *&eta;*^2^ is approximated from Welch's *F*. Before, a grouping variable with more than two groups gave an error.

* New `apa_clusters()` makes cluster profile tables from `parameters::cluster_analysis()` (or `parameters::model_parameters()` of a `kmeans()` model): each variable's mean in each cluster, with the cluster's size in its header and optional `cluster_names`. `apa_note()` says whether the means are *z* scores, names the method (*k*-means, hierarchical clustering with its linkage, or partitioning around medoids), and gives the variance the clusters account for (*R*^2^) and *N*. The factor analysis article has an example.
* `apa_htest()` puts different kinds of tests in one table. Give it a list of formulas named by test (e.g., `apa_htest(d, list(t = mpg + wt ~ am, chisq = vs ~ am, cor = mpg ~ hp))`), or a list of `htest` objects of different kinds (e.g., from `t.test()` and `chisq.test()`), which before gave an error. Each test gets a row, in the order given, with the same columns for every test: the variable, the test (which names its statistic), the statistic, its *df*, *p*, the effect size (named in each row), its value, and its confidence interval. The numbers are those of the tables of one kind of test, `effect_size` applies to the tests it concerns, and `apa_note()` combines the sentences of each kind. Descriptive statistics are left out, since they differ by kind.

## New models

* `apa_parameters()` and `apa_performance()` support linear models with robust standard errors fit with `estimatr::lm_robust()`, which gave an error before. The table shows estimatr's standard errors, degrees of freedom, and *p*-values: with clustered CR2 standard errors (estimatr's default for clustered data), each coefficient's Bell–McCaffrey *df* is shown in a *df* column, and the note cites Pustejovsky and Tipton (2018). The note names the type of standard errors, the clustering variable and its number of clusters, absorbed fixed effects, and weights. Lists of models and `apa_performance_comparison()` show *R*^2^ and its change, tested with robust Wald *F* tests of the added coefficients.

* `apa_parameters()` and `apa_performance()` support Tobit models fit with `AER::tobit()` (which gave an error before), `censReg::censReg()`, and `VGAM::vglm()` with the `VGAM::tobit()` family. Coefficients are effects on the latent, uncensored outcome, tested with Wald *z* tests, and the note cites Tobin (1958) and gives the number of observations censored at each limit (e.g., "*N* = 601, of which 451 were left-censored at 0"). `apa_performance()` shows Nagelkerke's *R*^2^, the residual *SD* of the latent outcome, and *AIC*, and lists of `AER::tobit()` models are compared with likelihood ratio tests. Panel `censReg` models, `vglm` models of the standard deviation, and lists of `censReg` or `vglm` models give an error.

* `apa_anova()` and `apa_parameters()` make ANOVA tables of mixed models fit with `afex::mixed()`, which gave an error before. With *F* tests (`method = "S"` or `"KR"`), the table and note are the same as for lmerTest models; with likelihood ratio tests (`method = "LRT"`, including generalized linear mixed models), the table shows *&chi;*^2^, *df*, and *p*; and with parametric bootstrap tests (`method = "PB"`), *p* comes from the bootstrap and the note gives the number of samples and cites Halekoh and Højsgaard (2014). The type of tests is read from the model.

* `apa_parameters()` supports causal mediation analyses fit with `mediation::mediate()`: the indirect effect (ACME), the direct effect (ADE), the total effect, and the proportion mediated, each with its confidence interval and *p*-value. Effects that differ between the treatment and control conditions (e.g., with a logistic outcome model or a treatment-by-mediator interaction) are averaged over them, or shown for each with `conditions = "separate"`. `apa_note()` names the treatment, mediator, and outcome, the values compared, how the intervals were computed (quasi-Bayesian or bootstrap), and *N*, and cites Imai et al. (2010) and Tingley et al. (2014). A new article, "Mediation", shows this approach and mediation as defined parameters of a lavaan model, with the same data.

* `apa_parameters()` makes tables of sensitivity analyses of causal mediation from `mediation::medsens()`: for the indirect effect, the direct effect, or both, the values at which the effect would be 0 if an unmeasured variable confounded the mediator and the outcome (the correlation between the residuals of the mediator and outcome models, *&rho;*, and the products of residual and of total *R*^2^). The note defines them and cites Imai et al. (2010). New column formats: `rho_sensitivity`, `R2_residual_product`, and `R2_total_product`. The Mediation article has an example.

* `apa_parameters()` and `apa_performance()` support generalized least squares models fit with `nlme::gls()` (e.g., repeated measures with correlated or unequal residual variances, without random effects). Coefficients are tested with *t* tests using nlme's degrees of freedom. As in tables of `nlme::lme()` models, the residual *SD* and the parameters of the residual structure (e.g., the residual correlation and the *SD* ratios of groups) are shown under a "Residual structure" heading below the fixed effects. `apa_note()` names the estimation method, describes the correlation structure and the variance function, and gives *N* and the number of clusters. `apa_performance()` shows *AIC*, *BIC*, and the residual *SD*. Lists of models and `apa_performance_comparison()` use likelihood ratio tests, refitting models fit by REML by maximum likelihood.

* `apa_parameters()` and `apa_performance()` support Bayesian regression models fit with rstanarm (`stanreg`) and brms (`brmsfit`). Coefficients are shown as posterior medians (*Mdn*) with 95% equal-tailed credible intervals (CrI) and the probability of direction (*pd*); the percentage in the region of practical equivalence, *R̂*, and effective sample sizes can be added. `apa_note()` names the model and package, the chains, iterations, and warmup, and each coefficient's prior (for brms, from `bayestestR::describe_prior()`, with flat priors named as such), says whether the chains converged (with a warning when they did not), and cites Goodrich et al. (2025) or Bürkner (2017) and Makowski et al. (2019). With a logit or log link, the exponentiated medians are shown too (e.g., *OR* or *IRR*, with `"Exp_CI"` for their credible intervals). Mixed models (e.g., `rstanarm::stan_lmer()`, or brms models with group-level terms) show the random effects below the fixed effects as for lme4 models, with the posterior median and credible interval of each standard deviation and correlation, and *N* gives the number of clusters. `apa_performance()` gives the Bayesian *R*^2^, ELPD, and LOOIC, and `apa_performance_comparison()` compares models without tests, by the Bayesian *R*^2^, ELPD, and each model's difference in ELPD from the best model with its standard error (from `loo::loo_compare()`). Lists of models show the Bayesian *R*^2^, ELPD, and LOOIC of each model, without tests. Stars and bold (`starred`, `bolded`) give an error, because these tables have no *p*-values. New column formats: `Median`, `pd`, `Rhat`, `ESS`, `ESS_tail`, `ESS_bulk`, `ROPE_Percentage`, `BF`, `ELPD`, `ELPD_diff`, `ELPD_diff_SE`, `LOOIC`, and `WAIC`.
* `apa_htest()` makes tables of Bayes factor tests from the BayesFactor package: `BayesFactor::ttestBF()`, `correlationBF()`, `proportionBF()`, and `contingencyTableBF()` results, or a list of results of one kind. Each row shows the posterior median of the effect (*&delta;*, *&rho;*, or the proportion), its equal-tailed credible interval, and BF~10~. `apa_note()` names the prior and its scale and cites Rouder et al. (2009) for *t* tests, Ly et al. (2016) for correlations, and Morey and Rouder (2026).
* `apa_parameters()`, `apa_performance()`, and `apa_performance_comparison()` support survey-weighted generalized linear models (`survey::svyglm()`), which gave an error before. Coefficients have design-based standard errors (Taylor series linearization or replicate weights) and *t* tests on the design's degrees of freedom, with exponentiated coefficients for logit and log links. `apa_note()` names the model and the survey package (Lumley, 2004), describes the design (strata, primary sampling units and stages, weights, and finite population correction) or its replicate weights, and gives *N* and the sum of the weights. `apa_performance()` gives the weighted *R*^2^ (Nagelkerke's pseudo-*R*^2^ for binomial and Poisson models) and the design-based *AIC* (Lumley & Scott, 2015). Lists of models are compared with design-based Wald *F* tests of the added terms (`survey::regTermTest()`), because the models have no likelihood, and by *R*^2^ and its change (Nagelkerke's pseudo-*R*^2^ alone for binomial and Poisson models). `apa_anova()` tests each term with a design-based Wald *F* test (Type II by default, or Type III), on the design's degrees of freedom, from `car::Anova()`; factors with several levels get one test. Before, `apa_anova()` gave these models the table of `lm` models (with a warning), whose tests ignored the design. Survey-weighted Cox models (`survey::svycoxph()`, which got the `coxph` table with a warning) have hazard ratios with design-based standard errors and *z* tests, a note that describes the design and gives *N*, the sum of the weights, and the number of events, the weighted concordance in `apa_performance()`, and design-based Wald *F* tests in lists. Survey-weighted ordinal regressions (`survey::svyolr()`) are supported too: coefficients with cumulative odds ratios and thresholds as for `polr` models, *t* tests on the design's degrees of freedom (from `summary()`, because `parameters` computes them incorrectly for these models), McFadden's pseudo-*R*^2^ from the weighted deviances, tests of each term in `apa_anova()`, and Wald *F* comparisons.
* `apa_parameters()`, `apa_performance()`, and `apa_performance_comparison()` support instrumental-variable regressions fit with `ivreg::ivreg()` (and the older `AER::ivreg()`), and fixed-effects models fit with fixest (`feols()`, `feglm()`, and `fepois()`, with or without instruments). Tables have the layout of `lm` tables (or of `glm` tables, with *OR* or *IRR*, for fixest GLMs), without standardized coefficients. The note names the instrumented predictors and their instruments, the absorbed fixed effects with their numbers of levels, how the standard errors were computed (e.g., "clustered by school (79 clusters)", from the model or from `vcov`), and the fixed-effect groups that fixest dropped. `apa_performance()` of IV models gives the tests of the instruments, one row per test: the first-stage (weak instruments) *F* for each instrumented predictor, the Wu–Hausman test, and Sargan's test for overidentified models. Linear fixed-effects models get *R*^2^ and the within *R*^2^. Lists of models are compared with Wald *F* tests of the coefficients each model adds, from each model's covariance matrix (`fixest::wald()` for fixest models), not with changes in *R*^2^. Several estimations from one fixest call (`fixest_multi` objects, e.g., `feols(c(y1, y2) ~ x)`, `split = ~group`, or `csw()`) are shown as a list of models named for the outcome, sample, or right-hand side that differs; only models that differ in their right-hand sides are compared with Wald tests. `apa_parameters(fit, stage = "first")` shows the first-stage regressions of IV models: the regression of each instrumented predictor on the instruments and the other predictors, under a heading row for each (for fixest models, with the model's fixed effects and standard errors).
* `apa_parameters()`, `apa_performance()`, and `apa_performance_comparison()` support regressions pooled after multiple imputation with mice: `mira` objects (from `with(imp, lm(...))` or `with(imp, glm(...))`) and `mipo` objects (from `mice::pool()`), which gave an error before. Coefficients are pooled with Rubin's rules, and each is tested with a *t* test on its own small-sample degrees of freedom (Barnard & Rubin, 1999), shown in a *df* column. Logistic and log-link models show exponentiated coefficients (e.g., *OR*), and `"FMI"` (a new column format) adds each coefficient's fraction of missing information. `apa_note()` gives the number of imputed data sets, the pooling rules, the link of `glm` analyses, and *N*, and cites Rubin (1987) and van Buuren and Groothuis-Oudshoorn (2011). `apa_performance()` gives *R*^2^ and adjusted *R*^2^ pooled with `mice::pool.r.squared()` (Harel, 2009) for `lm` analyses; mice pools no fit statistics for `glm` analyses, so they give an error that points to comparisons. Lists of models and `apa_performance_comparison()` use pooled Wald *F* tests of the added terms (`mice::D1()`, mice's default; Li et al., 1991). Only `lm` and `glm` analyses are supported.

## Table notes and citations

* The notes of lists of models whose *N* differs give one sentence with each model's *N* (e.g., "*N* = 2,963 (Gender: Male) and 2,803 (Gender: Female)." or "*N* = 32 (Models 1 and 2) and 27 (Model 3)."). Before, most such notes gave no *N*, and some gave one sentence per model.
* The notes of `apa_slopes()` give Johnson–Neyman intervals for models with a link function, such as logistic and Poisson regression (`glm()`, `lme4::glmer()`, and `glmmTMB::glmmTMB()`). The intervals are computed on the link scale (e.g., log odds), where the slope changes linearly with the moderator, and the note says so (e.g., "the slope of Extraversion (on the logit scale) is significant"). Before, they were given only for models with an identity link. Generalized linear models whose dispersion is estimated (e.g., Gaussian or Gamma) use *t* with the residual degrees of freedom, as their coefficient tests do; before, Gaussian `glm()` models used the normal distribution.
* The scale sentence of `apa_means()`, `apa_contrasts()`, and `apa_slopes()` notes for models with a link function (e.g., logistic regression) says whether predictions were back-transformed before or after averaging. Since modelbased 0.19.0, `estimate = "average"` and `"population"` default to `predict = "response"` for `glm` models, which back-transforms each prediction and then averages them; the note now says "each prediction was back-transformed from the logit scale before averaging". With `predict = "inverse_link"`, it says "predictions were averaged on the logit scale and then back-transformed". Before, both said "back-transformed from the logit scale", which described only the default `estimate = "typical"` (unchanged).

## Settings

* Variable labels can be set once for every table. `apa7_defaults(labels = c(ses = "Socioeconomic status", read_comp = "Reading comprehension"))` names these variables by their labels, as written, in every table and note: the rows of `apa_descriptives()`, `apa_cor()`, `apa_htest()`, `apa_reliability()`, `apa_loadings()`, and `apa_collinearity()`; the terms, headings, and notes of `apa_parameters()`, `apa_anova()`, `apa_means()`, `apa_contrasts()`, `apa_slopes()`, and `apa_subgroups()`; and the variables of `lavaan` and meta-analysis tables. In model terms, each variable is replaced by its label and factor levels are not (e.g., `ses [High]` becomes "Socioeconomic status–High", and an interaction with `grade` becomes "Socioeconomic status × Grade"). `apa7_defaults(labels = character(0))` removes them, and like the other settings, `apa7_defaults()` returns the previous labels so that they can be restored. The labels are stored in the `labels` property of `column_formats()`, which was reserved in apa7 0.3.0, so labels set there are now used, too.
* Variables with a `"label"` attribute, as in data imported from SPSS, Stata, or SAS with haven, or labeled with the labelled package, are named by it in every table and note, unless the default labels or the `labels` argument name them. Model tables read the attributes from the model's data. Before, the attributes were ignored; use `apa7_defaults(label_attributes = FALSE)` (or `options(apa7.label_attributes = FALSE)`) to ignore them again.
* Every table function that shows variable names takes `labels` (`apa_descriptives()` and `apa_chisq()` already did). Its labels are added to the default labels and replace them for the variables they name. Variables without a label are formatted as before (or shown as they are with `format_variable_names = FALSE`). `apa_performance()` takes `labels` too, for the outcomes of multivariate linear models and the instrumented predictors in the tests of instrumental-variable models.

## Other improvements and bug fixes

* Lists of `estimatr::lm_robust()` models with the same absorbed fixed effects now say in the note that the first model is tested against a model with only the fixed effects. Before, the note said "a model with only a constant", though the test was right.

* `apa_parameters()` of `estimatr::lm_robust()` models takes `ci` as a documented argument. It worked before, through `...`.

* Errors from `apa_htest()` (e.g., a grouping variable with one group, or an odds ratio of a larger table) and from the effect sizes of mixed models in `apa_anova()` name the function you called. Before, they named an internal function, and `apa_htest()` errors came wrapped in a purrr message.

* Errors and warnings raised inside apa7's internal functions name the function you called in every table function (e.g., `apa_reliability()`, `apa_loadings()`, `apa_cor()`, `apa_means()`, `apa_htest()` with test objects or Bayes factors, the convergence warnings of Bayesian models, and the warning about models that inherit an unchecked method). Before, many named an internal function (e.g., `vapply()` or `null_loglik()`), and some came wrapped in a purrr message.

* `apa_supported_models()` says that `censReg` panel models and lists of Tobit models are not supported.

* `apa_htest(effect_size = "cohens_w")` asks effectsize for the unadjusted Cohen's *w*, as it does for Cramér's *V* and *&phi;*. The next version of effectsize corrects *w* for small-sample bias by default, which would have changed the values and broken the column. The values shown do not change.

* New `apa_supported_models()` lists the classes of models and other objects that apa7's table functions take, like `insight::supported_models()`: a tibble with each class, the function that takes it, the class of the method that makes the table, whether it is supported, and a note on limits (e.g., `glm` models in `apa_anova()`, which have no *F* tests, and `vglm` models, which must have the `VGAM::tobit()` family). It is built from the classes each method was tested with, so it changes with the code. The error for a model without a table points to it.

* Lists of multivariate regressions (`lm(cbind(y1, y2) ~ x)`, class `mlm`) work in `apa_parameters()` and `apa_performance_comparison()`, which gave an error before. Each model is tested against the one before it (the first against a model with only a constant) with the approximate *F* of Pillai's trace for the added terms, from `anova.mlm()`: a starred *F* row in the rows layout, and *V*, *F*, *df*, and *p* columns in comparisons. Lists that mix multivariate and other models give a clear error.
* `apa_anova()` gives sequential (Type I) multivariate tests of `lm(cbind(y1, y2) ~ x)` fits, as for `manova()` fits. Before, it gave an error unless `type = 2` or `3` was given.
* `apa_parameters()`, `apa_performance()`, and `apa_anova()` warn, once per session, when a model inherits a method that apa7 has not checked for its class (e.g., a model that is also a `glm` or a `gam`), because the table's labels, tests, or note may not fit it. Before, such models got the other model's table without a warning. Objects that no method handles give a clear error instead of R's "no applicable method"; when the easystats packages support the model, the error suggests a basic table, `parameters::model_parameters(fit) |> apa_format_columns() |> apa_flextable()`.
* `matrix_display()` returns an object of class `apa7_latex` rather than `latex`, a class that other packages use too. When `Hmisc` was loaded (e.g., by the `mediation` package), printing the result gave the error "$ operator is invalid for atomic vectors", and apa7's `knit_print()` method would have displayed `Hmisc`'s own `latex` objects. The result is displayed the same way in documents, and is printed as LaTeX in the console.
* `matrix_display(include_names = FALSE)` works. Before, it always gave an error.
* A label that contains its variable's name as a word (e.g., `labels = c(hp = "Gross hp")`) is no longer applied twice. Before, lists of models and `apa_flextable()` with labels set by `apa7_defaults(labels = )` showed "Gross Gross hp", because the second pass labeled the "hp" in the label.
* Labels apply to variables whose names have periods or underscores (e.g., `labels = c(avg.ed = "Parents' education", read_comp = "Reading")`) in the terms of model tables. Before, these variables kept their formatted names ("Avg ed", "Read comp"), because parameters writes such names with spaces in model terms.
* `apa_performance_comparison()` gives an error for models that `apa_performance()` has no table for (e.g., `nls` models). Before, it compared them as if they were linear models: for instrumental-variable models, which are now supported, it gave *F* tests from changes in *R*^2^, which are not valid for them.
* The documentation of `apa_collinearity()`'s `"SE_factor"` column says that it is *GVIF*^1/(2*df*)^ for terms with more than 1 *df*, not &radic;*VIF* (as the column's header already did).

# apa7 0.3.0 _2026-12-01_

## Changes that can affect existing tables

These change the output of code that worked with apa7 0.2.0.

* `table_width` works the same way in every function that takes it (`apa_flextable()`, `apa_style()`, `apa_cor()`, `apa_chisq()`, and `pretty_widths()`): a proportion of the page width from 0 to 1, the name of a width (`"page"`, `"landscape"`, or `"column"`), or a named number (e.g., `c(landscape = .8)` or `c(cm = 10)`). Its default, `NULL`, is the new `table_width` setting of `apa7_defaults()` (1, the full width of the page, unless changed). This changes three functions:
  * `apa_cor()`: `table_width` was a width in inches.
  * `pretty_widths()`: `table_width` was a width in `unit`, with `NULL` for the page width.
  * `apa_style()`: `table_width` defaulted to 0 (only as wide as the contents); use `table_width = 0` for that.

  A number greater than 1 is still read as inches (or in `unit` in `pretty_widths()`), with a warning to write it with its unit (e.g., `c(inches = 5)`), and a table wider than its page fills the page. In `apa_cor()`, the table's width now matches `table_width`: before, the number column's adjustment made the table wider than requested (e.g., 6.71 rather than 6.5 inches), and very narrow tables could get a Variable column of negative width.
* The `accuracy` setting now changes the number of decimals in tables. Before, the default column formats kept the accuracy they had when apa7 was loaded, so `apa7_defaults(accuracy = .001)` did not change the decimals of most tables. Setting `column_formats` without `accuracy` in `apa7_defaults()` makes the formats' own accuracy the `accuracy` setting.
* `apa_parameters()` introduces the fixed and random effects of mixed models (`lme4`, `glmmTMB`, and `nlme`) with "Fixed effects" and "Random effects" heading rows, as `parameters::model_parameters()` does. Use `effect_headings = FALSE` to leave them out. The random-effects heading names the statistic of the *SD* rows (e.g., "Random effects (*SD*)"), and each cluster (grouping factor) gets a subheading with its terms indented below it, so cluster names are not repeated on every row. Correlations name their own statistic (e.g., "*r* (Constant, Days)"), and nested clusters are spelled out (e.g., "Classroom in School").
* `apa_cor()` passes its other arguments to `correlation::correlation()` rather than `psych::corTest()`. `adjust` is still accepted as `p_adjust`, and `use = "complete"` removes incomplete rows, each with a warning.
* `apa_chisq()` has been rewritten to work like the other table functions. It returns a tibble (an `apa7_tbl`) that is displayed as an APA-style table in documents, and `apa_note()` writes its note instead of the footer it added itself.
  * The variables are chosen with `variable` (the rows) and `by` (the columns), unquoted or quoted. A data frame with exactly two columns still works without them: the first column gives the columns of the table, and the second gives its rows, as before.
  * `percent` shows percentages of each column (`"column"`, the default, as before), of each row (`"row"`), or of the whole sample (`"total"`), or counts only (`"none"`), with `percent_digits` decimals. `total = TRUE` (default) adds a "Total" row and column.
  * `test` chooses the chi-square test of independence (`"chisq"`, default), Fisher's exact test (`"fisher"`), or no test (`"none"`). 2 × 2 tables use Yates's continuity correction unless `correct = FALSE`, and the note says so. When an expected count is below 5, the note says that the chi-square approximation may be inaccurate.
  * The effect size is *&phi;* for 2 × 2 tables and Cramér's *V* otherwise (`effect_size`). Before, it was the adjusted Cramér's *V* (labeled "Adj. Cramer's *V*") for every table.
  * The note gives the number of cases left out because of missing values, and `labels` names the variables.
  * The arguments that styled the flextable (e.g., `note`, `font_size`, and `table_width`) and `suppress_warnings` are deprecated. If any is given, a flextable is returned as before, with a warning. Pass the table to `apa_flextable()` instead, with `note = TRUE` for the note.
* `column_formats()` takes variable labels as `labels`, named by the variables (e.g., `c(parental_income = "Parental Income")`), as `apa_descriptives()` and `apa_chisq()` do. `variable_labels`, which was named by the labels, still works, with a warning. Both are reserved for a future version, in which they will be the default labels of every table function; no table function uses them yet. Its `intercept_text` and `starred_columns` arguments, which no function ever used, are deprecated: set the intercept label with `apa7_defaults(intercept_text = )` and stars with each table function's `starred`.
* `apa_cor()` returns a tibble (an `apa7_tbl`) that is displayed as an APA-style table in documents, like the other table functions, and `apa_note()` writes its note. Before, it returned a flextable with the note below it.
  * With apaquarto, use `#| apa-note: !expr apa7::apa_note(tbl)`. Otherwise, use `apa_flextable(tbl, note = TRUE)`, which lays out the table as before: numbered variables under a "Variable" header, correlation columns of equal width, and centered summary columns.
  * The probability note is now part of the note's paragraph, ending with a period, rather than a paragraph of its own.
  * The arguments that styled the flextable (`note`, `font_family`, `font_size`, `text_color`, `border_color`, `border_width`, `line_spacing`, and `table_width`) and `output` are deprecated. If any is given, a flextable is returned as before (or the table, for `output = "tibble"`), with a warning. Pass the table to `apa_flextable()`, which takes the same arguments, instead.
  * `column_formats` now formats the summary columns. Before, it was ignored.
* Tables of lists of models from `apa_parameters()` put the model comparison statistics (e.g., *R*^2^ and &Delta;*R*^2^) in rows below each model's parameters (and random effects), as in many hierarchical regression tables, rather than in columns. This makes room for more statistics without widening the table. Use `performance_layout = "columns"` for the earlier layout. In both layouts, the first model has no change statistics (before, lists of GAMs showed its *R*^2^ as its change). In rows, each kind of model has its own default statistics: its fit (e.g., *R*^2^ and &Delta;*R*^2^ for linear models, a pseudo-*R*^2^ for GLMs, and the marginal and conditional *R*^2^ for mixed models), the test of the change with its degrees of freedom in the label (e.g., *F*(1, 29) or *&chi;*^2^(2)), and *AIC* where it helps. The stars are on the test, which tests the first model against a model with only a constant (and the random effects of mixed models), as in hierarchical regression tables. The columns layout keeps its defaults.
* Three arguments were renamed so that the same idea has the same name everywhere. The old names still work, with a warning:
  * `apa_cor(p_value = )` is now `alpha`, as in `p2stars()` and `add_star_column()`.
  * `apa_p_star_note(x = )` is now `alpha`.
  * `add_break_columns(d = )` is now `data`, as in the other functions.
* Some models that inherit from a supported class get their own tables instead of the parent's, which did not fit them: `MASS::rlm` models got an `lm` table (with an ordinary-least-squares *&beta;* and nothing saying the fit was robust), `geepack::geeglm` models got a GLM table (without a test statistic, and with likelihood ratio tests and *AIC* in lists), and `manova()` models got an `aov` table. Conditional logistic (`survival::clogit`), tobit (`AER::tobit`), and survey-weighted (`survey::svyglm`) models, which would get Cox, parametric survival, or GLM tables with the wrong labels and notes, now give an error. See "New models" below.
* Notes say *p* ≤ .05 (and ≤ .01 and ≤ .001) where they explain stars or bold, matching the values that are marked: a *p*-value equal to a threshold has always been starred or bolded, but star notes (from `apa_p_star_note()` and `apa_cor()`), `apa_cor()`'s bold note, and Johnson–Neyman sentences said *p* < .05.
* `apa_note()` gives the sample size of every model table (e.g., "*N* = 32."), including `lm`, `glm`, ordinal, and multinomial models, so notes that were empty now have a sentence, and `apa_flextable(note = TRUE)` always adds a note to these tables. Mixed models give the number of clusters of each grouping factor (e.g., "*N* = 180 observations (Subject: 18 clusters)."). Lists of models give *N* once when the models share it.
* `apa_note()` puts non-breaking spaces (U+00A0) around comparison signs (=, <, >, ≤, ≥, ≠, ≈), so that "*N* = 32" or "*p* ≤ .05" never breaks across lines. Code that searches note text for `" = "` should search for `"\u00A0=\u00A0"` instead.
* Table notes are now single-spaced, even when the table is double-spaced. This applies to `apa_flextable(note = TRUE)`, `apa_cor()`, `apa_chisq()`, and footers styled by `apa_style()`. `line_spacing` now sets only the spacing of the header and body.

## New table functions

* New `apa_descriptives()` makes descriptive statistics tables ("Table 1"): *M* (*SD*) or *Mdn* (*IQR*) for continuous variables and *n* (%) for categorical variables, with a column for each group of `by` and for the whole sample, and optional tests of group differences (`test = "auto"`, `"chisq"`, or `"fisher"`). `apa_note()` says which statistics are shown and lists missing values.
* `apa_descriptives()` uses Fisher's exact test instead of the chi-square test for a categorical variable whose table has an expected count below 5, and the note names those variables (`test = "chisq"` or `"fisher"` chooses one test for all). New `missing = "row"` shows the missing values of each variable in a "Missing" row instead of the note, and `range = TRUE` adds a "Range" row (minimum and maximum) below each continuous variable.
* New `apa_reliability()` makes reliability and item analysis tables: for each item, *M*, *SD*, the corrected item–total correlation, and Cronbach's α if deleted, followed for each scale by the scale mean and *SD*, α with a confidence interval, McDonald's *ω*~total~, and the mean inter-item correlation. It handles several scales, reverse-keyed items, and items scored 0 or 1 (difficulty and KR-20), and `level = "scales"` gives one row per scale. `flag = .30` bolds item–total correlations below .30 and values of α if deleted above the scale's α, as `flag` bolds large *VIF*s in `apa_collinearity()`.
* `apa_descriptives()` selects `variables`, `by`, and `categorical`, and `apa_reliability()` selects the items in `scales` and `reverse`, with unquoted or quoted names or tidyselect helpers (e.g., `variables = c(age, starts_with("item")), by = group` or `scales = list(Anxiety = anx1:anx5), reverse = c(anx2, anx4)`).
* New `apa_means()`, `apa_contrasts()`, and `apa_slopes()` make tables of estimated marginal means, contrasts (e.g., pairwise comparisons after an ANOVA), and simple slopes (e.g., to probe a moderation effect) from `modelbased::estimate_means()`, `estimate_contrasts()`, and `estimate_slopes()`. They take a model (with the modelbased arguments, such as `by`, `contrast`, `trend`, and `p_adjust`) or the modelbased output. Other variables in `by` get heading rows, probabilities from logistic models have no leading zero, and `apa_note()` says what the values are, how the other predictors were held constant, on which scale the estimates are, which level was subtracted from which, and how *p*-values were adjusted for multiple comparisons. Moderator values set with a modelbased shortcut are named (e.g., `by = "x=[sd]"` gives "−1*SD* (12.23)", "*M* (14.23)", and "+1*SD* (16.23)", and `"x=[fivenum]"` gives the minimum, quartiles, median, and maximum), contrasts between such values (`contrast = "x=[sd]"`) are labeled by name (e.g., "+1*SD* − *M*"), and a numeric variable named in `by` without values (`by = "x"`) is set to its mean and 1 *SD* above and below it rather than to the 10 values that modelbased uses by default. `by`, `contrast` (in `apa_contrasts()`), and `trend` (in `apa_slopes()`) are named arguments, and their variable names can be quoted or unquoted (e.g., `apa_contrasts(fit, contrast = cyl, by = am)`). Models with variable names that are not syntactic (e.g., `` `Partner Status` ``), for which marginaleffects gives standard errors of 0 or `NA`, are refit with syntactic names, and the tables keep the original names.
* `apa_contrasts()` adds Cohen's *d* with its confidence interval for models of continuous outcomes with an identity link (e.g., `lm()` and `aov()`): each difference divided by the model's residual standard deviation, with an interval that accounts for the uncertainty in that standard deviation (as in `emmeans::eff_size()`). For mixed models, give the standard deviation with `sd`. `effect_size = FALSE` leaves *d* out, and `apa_note()` says how it was computed.
* The note of `apa_slopes()` gives the Johnson–Neyman intervals (Johnson & Neyman, 1936) when the slope depends on a single continuous moderator through a two-way interaction: the values of the moderator, within its observed range, at which the slope is significant. The boundaries are computed exactly from the coefficients and their covariance matrix, rather than from a grid of moderator values. `johnson_neyman = FALSE` leaves them out.
* New `apa_n_factors()` makes a factor retention table from `parameters::n_factors()`: each method (e.g., parallel analysis, Velicer's minimum average partial test, and the Kaiser criterion) with the number of factors it suggests, the numbers supported by the most methods bolded, and method names spelled out. With `table = "agreement"`, each suggested number of factors gets a row with the number of methods that suggest it and the cumulative variance explained. It can run `parameters::n_factors()` on a data frame or format its output, and `apa_note()` names the number of factors supported by the most methods.
* New `apa_collinearity()` makes tables of collinearity diagnostics from `performance::check_collinearity()`: the variance inflation factor (*VIF*) of each predictor with its confidence interval, and tolerance (or the standard-error inflation factor and the tolerance interval). Terms with more than 1 *df* get generalized *VIF*s, models with several parts (e.g., zero-inflated models) get a heading for each part, and `flag = 10` (or 5) bolds large *VIF*s. `apa_note()` names the terms with generalized *VIF*s, explains the *VIF*s of interaction terms, and defines tolerance.
* New `apa_htest()` runs *t* tests (Welch's or Student's, two-group or one-sample), Wilcoxon rank-sum and signed-rank tests, correlation tests (Pearson, Spearman, or Kendall), and chi-square tests of independence on the variables in a data frame, and makes a table with one row per outcome (e.g., `apa_htest(d, mpg + hp ~ am)`). It shows group means and standard deviations (or medians) under group spanners, the test statistic, *df*, *p*, and an effect size with a two-sided confidence interval: Cohen's *d* or Hedges' *g*, the rank-biserial correlation, or Cramér's *V*, *φ*, or Cohen's *w*. Effect sizes are computed from the data, so they do not depend on where the function is called, and Cohen's *d* for Welch's test is exact rather than approximated from *t*. `apa_note()` says which tests were done, how *d* was standardized, and what the abbreviations stand for.
* `apa_htest()` runs paired *t* tests and Wilcoxon signed-rank tests of paired variables with `Pair()` in the formula (e.g., `apa_htest(d, Pair(pre, post) ~ 1)`, or several pairs joined with `+`). Paired *t* tests show *d*~av~ by default, which is comparable to *d* for independent groups; *d*~z~, *d*~rm~, and Hedges' *g* versions come from `effectsize::repeated_measures_d()`. New `pair_labels` argument sets the headings above each pair's descriptive statistics.
* `apa_htest()` accepts test results already computed: an `htest` object from `t.test()`, `wilcox.test()`, `cor.test()`, or `chisq.test()`, or a list of them. Effect sizes are computed from what the objects keep (exactly for one-sample and paired *t* tests and for chi-square tests of independence, and approximately for two-sample *t* tests), and `apa_note()` says how.
* New `apa_subgroups()` makes a table of a subgroup analysis of a meta-analysis fit with `metafor::rma()`: each subgroup's *k*, pooled estimate, confidence interval, *p*, and *I*^2^, followed by the overall estimate. By default, each subgroup has its own *&tau;*^2^ and the subgroups are compared with *Q*~between~; with `tau2 = "common"`, the estimates and the test (*Q*~M~, or *F* with the Knapp–Hartung adjustment) come from a meta-regression with the subgroup as a moderator. `apa_note()` describes the model and gives the test of subgroup differences.
* New `apa_publication_bias()` makes a table of tests and corrections for publication bias in meta-analyses fit with `metafor::rma()`: Egger's regression test with its limit estimate, Begg and Mazumdar's rank correlation test, trim and fill with the number of imputed studies and the adjusted estimate, and (optionally) the fail-safe *N*. Adjusted estimates are on the same scale as in `apa_parameters()`, and `apa_note()` gives the unadjusted pooled estimate and describes each method.

## New models

* `apa_anova()` makes *F* tables of the fixed effects of linear mixed models from `lme4::lmer()` or `lmerTest::lmer()`, and formats ANOVA tables from lmerTest's `anova()`. Tests come from lmerTest, with Kenward-Roger (default, as in `apa_parameters()`) or Satterthwaite (`ddf = "Satterthwaite"`) denominator degrees of freedom, and are Type III by default. The table shows *df*~effect~, *df*~error~, *F*, and *p*. Partial effect sizes, computed from *F* and its degrees of freedom, are shown only when requested (e.g., `effect_size = "eta"`). `apa_note()` gives the type of tests, the degrees-of-freedom method, and how the effect size was computed.
* `apa_anova()` makes tables of multivariate analyses of variance from `manova()`, from `lm()` with several outcomes (`lm(cbind(y1, y2) ~ x)`), and from `car::Anova()` tables of such models. Each effect has its multivariate statistic (Pillai's trace by default; `test = "Wilks"`, `"Hotelling-Lawley"`, or `"Roy"`), its approximate *F* test with *df*~1~ and *df*~2~, and partial *&eta;*^2^ computed from the approximate *F*. Sums of squares are sequential by default, and `type = 2` or `3` gives `car::Anova()` tests. `univariate = TRUE` shows the ANOVA of each outcome under its own heading instead. `apa_note()` names the statistic, the outcomes, *N* (when the model, rather than a `car::Anova()` table, is given), and the type of sums of squares. Before, `manova()` models were treated as `aov` models, and multivariate `lm()` models gave an error.
* `apa_parameters()` and `apa_performance()` support multinomial logistic regression models fit with `nnet::multinom()`. Each outcome category gets a heading row naming its comparison with the reference category (e.g., "Part time vs. Not working"), with its coefficients indented below it (or `category_headings = FALSE` for labels such as "Part time: Constant"). Exponentiated coefficients are odds ratios relative to the reference category, labeled *OR*, and `apa_note()` names the reference category. `apa_performance()` reports McFadden's pseudo-*R*^2^, and lists of multinomial models are compared with likelihood ratio tests.
* `apa_parameters()` and `apa_performance()` support zero-inflated and hurdle count models fit with `pscl::zeroinfl()` and `pscl::hurdle()`. The count model and the zero model appear under their own headings ("Count model", and "Zero-inflation model" or "Zero hurdle model"; or labels such as "Zero-inflation: Ment" with `component_headings = FALSE`), and only the count model's coefficients are exponentiated (*IRR*). `apa_note()` names the count distribution, gives the negative binomial dispersion parameter, and says what the zero model's coefficients mean. Lists of these models are compared with likelihood ratio tests.
* `apa_parameters()` and `apa_performance()` support beta regression models fit with `betareg::betareg()`, for outcomes between 0 and 1 such as proportions. The mean model and the precision model (*&phi;*) are under their own headings (or labeled with `component_headings = FALSE`), and with a logit link, the mean model's exponentiated coefficients are odds ratios (*OR*). A constant precision is shown as one *&phi;* row without a test. `apa_note()` names the links and gives *N*. `apa_performance()` shows betareg's pseudo-*R*^2^ and *AIC*, and `apa_performance_comparison()` compares nested models with likelihood ratio tests.
* `apa_parameters()` and `apa_performance()` support quantile regression models fit with `quantreg::rq()`. Coefficients are tested with *t* tests, with standard errors chosen with the new `se` argument (Hendricks–Koenker sandwich estimates by default), and `apa_note()` names the quantile and the standard errors. Models with several quantiles (e.g., `tau = c(.25, .5, .75)`) show each quantile's estimates side by side under column spanners, or stacked under heading rows with `quantiles = "rows"`. `apa_performance()` shows the Koenker–Machado *R*^1^ and *AIC* of each quantile, and lists of models are compared by *R*^1^ and *AIC*, without tests.
* `apa_parameters()` and `apa_performance()` support robust regression models fit with `MASS::rlm()` and `robustbase::lmrob()`. The table has the layout of a linear regression without standardized coefficients, and `apa_note()` names the estimator and its weights (e.g., MM-estimation with bisquare weights), says how the standard errors were computed, and gives *N* and the number of cases with weights below .10. `apa_performance()` shows the robust *R*^2^ and residual scale of `lmrob` models and the robust scale of `rlm` models. `apa_performance_comparison()` compares nested `lmrob` models with robust Wald tests and `rlm` models without tests. Before, `rlm` models got an ordinary linear regression table, and `lmrob` models gave an error.
* `apa_parameters()` and `apa_performance()` support Cox proportional hazards models fit with `survival::coxph()`. Coefficients are tested with *z* tests, and their exponentiated values are hazard ratios (*HR*). `apa_note()` names the model and gives the number of cases and of events. `apa_performance()` shows Nagelkerke's pseudo-*R*^2^, the concordance index (*C*), and *AIC*, and `apa_performance_comparison()` compares nested models with likelihood ratio tests.
* `apa_parameters()` and `apa_performance()` support parametric survival models fit with `survival::survreg()` (accelerated failure time models). Coefficients are changes in log survival time, tested with *z* tests, and their exponentiated values are time ratios (*TR*). The log of the scale parameter has its own row, tested only for Weibull models (where it tests the exponential model). `apa_note()` names the distribution and gives the number of cases and of events. `apa_performance()` shows Nagelkerke's pseudo-*R*^2^, the concordance index (*C*), and *AIC*, and `apa_performance_comparison()` compares nested models with likelihood ratio tests.
* `apa_parameters()` and `apa_performance()` support generalized additive models fit with `mgcv::gam()` and `mgcv::bam()`. The table has the parametric terms (coefficients, standard errors, and *t* or *z* tests) and the smooth terms (effective degrees of freedom and approximate *F* or *&chi;*^2^ tests) under their own headings (`terms = "parametric"` or `"smooth"` shows one kind). Smooth terms are labeled by type and variables (e.g., "s(Age)", "te(Longitude, Latitude)"), with a row for each level of a factor-`by` variable, and `apa_note()` names the method that estimated the smoothing parameters. `apa_performance()` gives the adjusted *R*^2^ and the deviance explained. Lists of GAMs are compared by *R*^2^ and *AIC*, without nested tests, which are not well defined for penalized smooths.
* `apa_parameters()` and `apa_performance()` support generalized estimating equations fit with `geepack::geeglm()`. Coefficients have geepack's robust (sandwich) standard errors, exponentiated coefficients by link (e.g., *OR*), and Wald *z* tests, and the estimated working correlation (*&alpha;*) is shown below them (`correlation_rows`). `apa_note()` names the link, the working correlation, the kind of standard errors, and the numbers of observations and clusters. `apa_performance()` gives QIC and QIC~u~ rather than *AIC* or *R*^2^, and lists of models are compared by QIC with Wald tests of the added terms. Before, `geeglm` models were treated as GLMs: the table had no test statistic, and lists got likelihood ratio tests and *AIC*, which GEE models do not have.
* `apa_parameters()` and `apa_performance()` support mixed models fit with `glmmTMB::glmmTMB()`. Fixed effects are tested with *z* tests, coefficients of log and logit links are exponentiated by default (e.g., *IRR* for negative binomial models), and random effects are shown as for `lme4` models. Zero-inflation and dispersion parts appear under their own headings ("Zero-inflation model", "Dispersion model"), and `apa_note()` gives their scale. glmmTMB models also work in lists of models and in `apa_performance_comparison()`.
* `apa_parameters()` and `apa_performance()` support linear mixed models fit with `nlme::lme()`. Fixed effects are tested with *t* tests using nlme's degrees of freedom, random effects are shown as for `lme4` models, and parameters of residual correlation structures (e.g., `corAR1()`) and variance functions (e.g., `varIdent()`) are shown below the residual *SD*. `apa_note()` names the structures and says how the degrees of freedom were computed. `lme` models also work in lists of models and in `apa_performance_comparison()`.
* `apa_parameters()` and `apa_performance()` support ordinal mixed models (cumulative link mixed models fit with `ordinal::clmm()`). The predictors and thresholds are displayed as for `ordinal::clm()` models (Wald *z* tests, cumulative odds ratios for logit links, and untested thresholds), and the random effects as for `lme4` models. `apa_performance()` shows the marginal and conditional *R*^2^ and *AIC*, and `apa_performance_comparison()` compares nested models with likelihood ratio tests.
* `apa_performance()` makes fit-index tables for `lavaan` models (e.g., from `lavaan::cfa()` and `lavaan::sem()`): the model *&chi;*^2^ test, CFI, TLI, RMSEA with its 90% confidence interval, and SRMR (or any of these plus AIC and BIC). Models fit with robust estimators (e.g., MLR or WLSMV) show the scaled *&chi;*^2^ test and robust (or scaled) indices. `apa_note()` gives the sample size, the estimator, and how missing data were handled, and defines the abbreviations. Lists of lavaan models give one row per model.
* `apa_parameters()` makes parameter tables for `lavaan` models. Fully standardized estimates (*&beta;*) with their standard errors and *p*-values are shown by default (`standardize = FALSE` for unstandardized estimates), under headings for factor loadings (e.g., Visual → x1), regressions (e.g., Speed ← Visual), correlations (e.g., Visual ↔ Textual), and defined parameters such as indirect effects. Variances, intercepts, and thresholds can be added. Parameters fixed to set the scale are not tested, and `apa_note()` names them, along with the estimator, the standardization, and robust or bootstrap standard errors.
* `apa_parameters()` supports multiple-group `lavaan` models. The groups are shown side by side under column spanners (or stacked under group headings with `groups = "rows"`), and `apa_note()` gives each group's size and names the parameters constrained to be equal across groups.
* `apa_loadings()` and `apa_factor_cor()` accept `lavaan` models. The loading matrix shows the fully standardized loadings, sorted as for exploratory analyses, with loadings fixed at 0 left blank (cross-loadings are shown), and the factor correlation table shows the standardized latent correlations. `apa_note()` gives the sample size and the estimator.
* `apa_performance_comparison()` compares nested `lavaan` models (e.g., the configural, metric, and scalar models of a measurement invariance analysis), each with the one before it. Each row shows the model's fit and, under a "Change from previous model" spanner, the *&chi;*^2^ difference test from `lavaan::lavTestLRT()` (scaled for robust estimators) and the changes in CFI and RMSEA (or TLI and SRMR). `apa_note()` names the difference test.
* `apa_cor()` computes its correlations with `correlation::correlation()` (now imported) rather than `psych::corTest()`, so the table can show Spearman, Kendall, robust, partial, or multilevel correlations with the new `method`, `p_adjust`, and `partial` arguments, and other arguments are passed to `correlation::correlation()`. The defaults (Pearson correlations, pairwise deletion, and unadjusted *p*-values) give the same tables as before. Variable names with spaces work for every kind of correlation, because `apa_cor()` uses internal names while computing them. `apa_cor()` also accepts the output of `correlation::correlation()`. The note says what kind of correlations are shown and how the *p*-values were adjusted for multiple comparisons.
* `apa_parameters()` and `apa_performance()` support meta-analyses fit with `metafor::rma()`. For models without moderators, `apa_parameters()` shows each study's effect size, confidence interval, and percentage of the total weight, followed by the pooled estimate under a rule. The effect-size column is named by the measure (e.g., *g*, *r*, or *RR*); ratios are exponentiated, and Fisher's *z* values are converted back to correlations (`transform = FALSE` keeps the analysis scale). Meta-regressions get a coefficient table, with exponentiated coefficients for ratio measures. `apa_performance()` gives *k*, *Q*, *&tau;*^2^, *I*^2^ (and *&tau;*, *H*^2^, and confidence intervals), and, for meta-regressions, the test of the moderators and *R*^2^. `apa_note()` names the measure and the model (including the estimator of *&tau;*^2^ and the Knapp–Hartung adjustment) and gives the test of the pooled estimate, its prediction interval, and the test of heterogeneity. Multilevel meta-analyses fit with `metafor::rma.mv()` (random intercepts at one or more nested levels, e.g., effect sizes in studies) get the same tables, with each level's variance component (*&sigma;*^2^) and the multilevel *I*^2^ (Cheung, 2014). A new article describes the tables.

## Table notes and citations

* Articles cited in table notes (e.g., for trim and fill or the multilevel *I*^2^) can be resolved by citeproc and added to the reference list. apa7 comes with a BibTeX file of these references, and `apa7_write_bib()` copies it to a document's folder. With the new `citations` argument of `apa_note()` (or `options(apa7.citations = )`), citations are written as Pandoc citation keys (`"keys"`, e.g., `[@duvalTrimFillSimple2000]`) or as text (`"text"`, e.g., "(Duval & Tweedie, 2000)"). The default, `"auto"`, writes a key when a Quarto or R Markdown document is being rendered and its bibliography has that entry, and text otherwise, so listing the file in the document's `bibliography` is enough. A bibliography set for a whole Quarto project or folder (in `_quarto.yml` or `_metadata.yml`) is found, too. References cited in notes inside flextables (from `apa_flextable(note = TRUE)`, `apa_cor()`, and `apa_chisq()`) are added to the document's reference list: ftExtra formats such a note on its own, so apa7 adds the keys to the document's `nocite` field when the table is printed. The keys are those of Zotero's Better BibTeX extension. Notes cite the methods they name: Kenward–Roger and Satterthwaite degrees of freedom, Greenhouse–Geisser and Huynh–Feldt corrections, generalized *&eta;*^2^, Feldt's confidence interval for &alpha; and McDonald's *&omega;*~total~, the generalized *VIF*, paired-samples *d*, Holm and Benjamini–Hochberg adjustments, the DerSimonian–Laird estimator and Knapp–Hartung adjustment, the multilevel *I*^2^, publication-bias methods, the MLM and MLR estimators and scaled *&chi;*^2^ difference tests of `lavaan`, and pseudo-*R*^2^ (Tjur, Nagelkerke, McFadden, and the marginal *R*^2^ of mixed models), which notes of lists of models now define.

## Settings

* `apa7_defaults()` sets all of apa7's settings in one place: new `print` and `citations` arguments set the `apa7.print` and `apa7.citations` options. Its other simple settings (`accuracy`, `font_family`, `intercept_text`, `width_aware_padding`, and `page_width`) are now R options, too (`apa7.accuracy`, `apa7.font_family`, `apa7.intercept_text`, `apa7.width_aware_padding`, and `apa7.page_width`), so they can be set with `options()`, including in an `.Rprofile` file, before apa7 is loaded. `apa7_defaults()` checks its values before changing anything, and it returns the previous values of the settings it changed, which `do.call(apa7_defaults, old)` restores (before, it returned the settings' environment itself, which changed along with the settings). `apa7_defaults(reset = TRUE)` now restores the same *p*-value formatter that is used when apa7 is loaded.
* New `page_width` setting in `apa7_defaults()` sets the width of the text area that tables fill: a number in inches, or the name of a paper size, whose width less APA's 1-inch margins is used (e.g., `apa7_defaults(page_width = "a4")` for 6.27 inches). The paper sizes are those of Typst's `page` function (e.g., `"a4"`, `"a5"`, `"us-letter"`, `"us-legal"`). `apa_flextable()`, `apa_cor()`, and `pretty_widths()` use it in place of the fixed 6.5 inches (the width of letter-size paper with 1-inch margins, which is still the default).
* Tables can be made for landscape pages and for two-column documents without changing the page width. `table_width = "landscape"` fills the text area of a landscape page, `table_width = "column"` fills one column of a two-column page, and `table_width = "page"` (or `"portrait"`) fills a portrait page, in every table function. A named number gives a proportion of one of these widths (e.g., `c(landscape = .8)`) or a width in `inches`, `cm`, or `mm` (e.g., `c(cm = 10)`).
  * New `landscape_width` and `column_width` settings in `apa7_defaults()` give these widths in inches. By default, they follow `page_width`: the paper's height less 1-inch margins (9 inches for letter-size paper), and the width of a column in apaquarto's two-column journal mode (`documentmode: jou`), which has 0.75-inch margins and a gutter of 4% of the text width (3.36 inches for letter-size paper).
  * New `table_width` setting in `apa7_defaults()` sets the default width of tables (e.g., `apa7_defaults(table_width = "column")` in a two-column document). Proportions given to a table function are then proportions of that width.
  * New `apa7-width` chunk option (`apa7.width` in R Markdown) sets the width of the tables made in one code chunk, including tables printed automatically, without changing any other table (e.g., `#| apa7-width: landscape`, or `#| apa7-width: {landscape: .8}`). A `table_width` given to a function overrides it. A chunk with apaquarto's `apa-twocolumn: true`, which spans a table across both columns of a two-column page, makes the table as wide as the page.
  * When `page_width` and `table_width` are not set with `apa7_defaults()`, the document being rendered supplies them: its `papersize` (e.g., `papersize: a4`) sets the paper, and apaquarto's `documentmode` sets the margins (0.75 inches on each side in journal mode and 1.5 inches on the left in thesis mode). In journal mode (`documentmode: jou`), which sets the text in two columns, tables are as wide as a column unless a chunk or function asks for another width, and a table with `apa-twocolumn: true` spans both columns.
  * The Getting Started article has a new section on table widths.
* New `font_size` setting in `apa7_defaults()` (the `apa7.font_size` option) sets the font size of all tables and their notes (12 points by default). `apa_flextable()`, `apa_style()`, `apa_cor()`, and `apa_chisq()` use it unless `font_size` is given.
* New `line_spacing` setting in `apa7_defaults()` (the `apa7.line_spacing` option) sets the spacing of the headers and bodies of all tables (2, double spacing, by default; APA style also allows 1.5 or single spacing in tables). `apa_flextable()`, `apa_style()`, `apa_cor()`, and `apa_chisq()` use it unless `line_spacing` is given. Notes stay single-spaced.

## Other improvements and bug fixes

* `apa_parameters()` and `apa_performance()` of multivariate linear models (`lm(cbind(y1, y2) ~ x)`) gave an internal error and a single residual *SD* for all outcomes. Now `apa_parameters()` shows each outcome's coefficients (*B*, *SE*, &beta;, *t*, *p*) under a heading for each outcome, or side by side with `outcomes = "columns"`, and the note says that they come from separate regressions. `apa_performance()` gives a row for each outcome with its *R*^2^, adjusted *R*^2^, and residual *SD* (and its overall *F* test with `metrics = "all"`). Lists of multivariate models give an error saying that they are not supported yet.
* New `performance_layout` argument for lists of models in `apa_parameters()`: `"rows"` puts the model comparison metrics (e.g., *R*^2^ and &Delta;*R*^2^) in rows below each model's parameters (and random effects), with their values in the first value column, as in many hierarchical regression tables. The default, `"columns"`, keeps them in columns as before.
* New `random_scale` argument for mixed models in `apa_parameters()`: `"sd"` (default) for standard deviations and correlations, or `"variance"` for variances and covariances. `apa_note()` defines the symbols.
* `apa_flextable()` keeps the table width set by `table_width` when `pretty_widths = TRUE`. Before, `pretty_widths()` reset it to the full width, so in HTML a table could be stretched wider than its columns.
* Decimal-aligned columns in `apa_flextable()` tables are centered in HTML as well as in Word.
* Named character vectors can select columns in every argument that takes tidyselect selections (e.g., the items in `scales` and `reverse` of `apa_reliability()`, or `variables` of `apa_descriptives()`): the names are ignored. Before, tidyselect read them as new names and gave the error "Can't rename variables in this context", so a lookup vector such as `c(A1 = "Am indifferent to the feelings of others")` could not be used.
* `apa_performance()`, `apa_performance_comparison()`, and `apa_parameters()` with a list of models no longer pass on insight's warning about variable names quoted in backticks (e.g., `` `SAT-V` ``), which read well in tables and give the same results as other names. Other warnings are passed on as before.
* `apa_cor()` centers every summary column (e.g., *SD*, which was off-center when its values had different numbers of digits).
* `apa_cor()` lines up correlations on the decimal point when there are no star columns (`star_significant = FALSE` or `bold_significant = TRUE`), and lines up the summary columns (e.g., *M*, Skewness, and Kurtosis) on the decimal point.
* `apa_flextable()` no longer re-formats row labels that `apa_parameters()` (for `lme4` and `glmmTMB` models) and `apa_htest()` have already formatted. Before, random-effect labels such as "Subject: *r* (Constant, Days)" lost their spacing and commas in flextables.
* `apa_performance_comparison()` can star more than one column (e.g., `starred = c("deltaR2", "F")`). Before, it gave an error.
* `apa_flextable()` no longer gives the error "Tibble columns must have compatible sizes" when formatting combines or drops columns: confidence-interval bounds (`CI`, `CI_low`, and `CI_high`, as in the output of `parameters::parameters()`) or `df_error` beside `t`.
* `apa_format_columns()` combines the confidence-interval columns of each column spanner (e.g., `Model 1_CI`, `Model 1_CI_low`, and `Model 1_CI_high`) into one interval column with its own level (e.g., "Model 1_95% CI"). Before, it gave an error. A `CI` column without its bounds is left as it is.
* `apa_format_columns()` puts the degrees of freedom in the *t* header (e.g., *t*(28)) when it drops the `df_error` column. Before, the header was *t*, and the degrees of freedom were lost.
* `apa_flextable(note = TRUE)` adds the note of tables of several models from `apa_parameters()`. Before, it gave an error, because the note's information was lost along the way.
* `apa_parameters()`, `apa_performance()`, and `apa_performance_comparison()` give an error for conditional logistic regression models (`survival::clogit()`), tobit models (`AER::tobit()`), and survey-weighted GLMs (`survey::svyglm()`), which are not supported yet. Before, they got the table of the class they inherit from (Cox models, parametric survival models, and GLMs), with labels or notes that do not fit them (e.g., hazard ratios for what are odds ratios).
* `apa_parameters()` works for glmmTMB models without random effects (e.g., a beta regression with a dispersion formula). Before, it gave an error.
* `pivot_wider_name_first()` uses its `names_prefix`, `names_sep`, and `names_vary` arguments, which it accepted but ignored. For example, `names_prefix = "Model "` turns `names_from` values 1 and 2 into the spanners "Model 1" and "Model 2". The defaults give the same names as before.
* `header_align_vertical` in `apa_flextable()` and `apa_style()` aligns the header cells of every table. Before, it applied only when the first column was named `Variable` or `Predictor`, and other headers were always top-aligned.
* Every error, warning, and message uses cli formatting and names the function you called (e.g., `apa_anova()`), with hints in separate lines. When a model needs a package that is not installed (e.g., car for Type 2 and 3 sums of squares, or lavaan), `rlang::check_installed()` offers to install it in interactive sessions.
* The documentation of every argument was reviewed. Descriptions that contradicted the defaults were corrected (e.g., `trim_leading_zeros` and `add_plusses` in `align_chr()`, `inline` in `apa_p()`, `bracket` in `matrix_display()`, `type` in `add_list_column()`, and `right_tag` in `tagger()`), and units, accepted values, and defaults were added (e.g., `apa_flextable()` and `apa_style()` sizes are in points). `apa_note()` lists every table function whose notes it writes, and `apa_performance()` lists its default metrics for each kind of model.
* The documentation of `table_width` in `apa_flextable()`, `apa_style()`, and `apa_chisq()` now says that it is a proportion of the container's width (from 0 to 1), not a width in pixels. A `table_width` that is not a valid width now gives a clear error instead of flextable's "width is > 1".

# apa7 0.2.0 _2026-11-21_

* New `apa_anova()` makes APA-style ANOVA source tables for `aov` and `lm` models (Type 1 sums of squares, or Types 2 and 3 via `car::Anova()`), repeated-measures `aov` models with `Error()` strata, `afex` models, and tables from `stats::anova()` and `car::Anova()`. Effect sizes (partial, non-partial, or generalized *η*^2^, *ω*^2^, or *ε*^2^) and their two-sided confidence intervals come from `effectsize`.
* New `apa_note()` writes the text of a table note. For `apa_parameters()` tables of regression models (including lists of models and `lme4` models), it says which robust standard errors were used, how mixed-model degrees of freedom were approximated, and that ordinal thresholds are not tested, and it defines the standardized coefficient, exponentiated coefficient (e.g., *OR*), confidence interval, and *R*^2^ change columns. For `apa_loadings()` and `apa_factor_cor()` tables, it gives the extraction method and rotation, says that oblique loadings are pattern coefficients, and explains omitted and bolded loadings and the *h*^2^, *u*^2^, and Complexity columns. For `apa_anova()` tables, it gives the type of sums of squares, which effects have sphericity-corrected degrees of freedom (`afex` models), what the effect size and *MSE* stand for, and what stars or bold values mean. With apaquarto, use it as `#| apa-note: !expr apa7::apa_note(tbl)`. Without apaquarto, `apa_flextable(note = TRUE)` places the note below the table.
* `apa_parameters()` now returns the ANOVA table for `aov`, repeated-measures `aov`, and `afex` models. Before, `aov` models were treated as `lm` models and gave a coefficients table.
* `apa_loadings()` has been reworked:
  * It now returns an `apa7_tbl`, so it renders as a flextable in Quarto and R Markdown. It supports `psych::principal()` as well as `psych::fa()`, and output from `parameters::factor_analysis()` and `parameters::principal_components()` (including unrotated components from `stats::prcomp()`).
  * New `bold_max` argument bolds the largest loading in each row.
  * New `factor_names` argument relabels the factors.
  * New `variance` argument adds rows for the sum of squared loadings and the proportion and cumulative proportion of variance explained, with a rule above them.
  * New `communality`, `digits`, and `format_variable_names` arguments. `apa_flextable()` no longer reformats item text in the `Variable` column.
  * Small loadings are now blank strings rather than `NA`.
  * The unused `column_formats` argument has been removed.
* New `apa_factor_cor()` makes a table of factor correlations from obliquely rotated `psych::fa()`, `psych::principal()`, and `parameters::factor_analysis()` solutions.
* `column_format()` gains an `abbreviation` slot that says what a header stands for (e.g., `"standardized coefficient"` for &beta;). `apa_note()` defines every abbreviated header in a table from these slots, for any table type, so setting the slot in `column_formats` adds or changes a definition. The default column formats define common abbreviations (e.g., CI, *AIC*, *BIC*, RMSEA, effect sizes, and *R*^2^ variants), and `column_formats()` gains a `get_abbreviations` getter. New column formats `h2`, `u2`, and `Complexity` set the headers of those `apa_loadings()` columns.
* `apa_flextable()` gains a `note` argument: `TRUE` adds the note from `apa_note()` below the table, and a character string adds a custom note. The note does not affect column widths.
* `apa_flextable()` leaves alone any columns named in a `"no_format_columns"` attribute of the data, and draws a rule above the row named in a `"rule_above"` attribute.
* Partial *η*^2^ columns (`Eta2_partial`) are now headed *η*^2^~p~. New column formats: `Sum_Squares`, `Mean_Square`, `Eta2_generalized`, `Omega2`, `Omega2_partial`, `Epsilon2`, and `Epsilon2_partial`.

* `make_apaquarto()` and `install_apaquarto()` now list missing packages separately and ask a short "Install them now?" question, so the prompt is readable in the console (e.g., R on macOS). New `ask` argument installs missing packages without asking when `FALSE`. If installation is declined, the function stops and prints the `install.packages()` command to run.

# apa7 0.1.3 _2026-05-26_

* Used AI (Claude) and old-fashioned effort to generate a more complete set of unit tests, fix minor bugs, and make documentation more consistent.
* User prompted to install any missing packages when running the `make_apaquarto` shiny app locally.

# apa7 0.1.1 _2025-09-07_

* Not released to CRAN; these changes reached CRAN in 0.1.3.
* Fix `align_chr` so that setting `format_numeric_character = FALSE` works. 
* `list_column` gains a `unite` parameter that joins list and text columns. 
* `add_star_column` no longer add stars if the column value is missing.

# apa7 0.1.0 _2025-09-10_

* Initial Cran Release

# apa7 0.0.0.9002

* removed apaquarto installation functions

# apa7 0.0.0.9001

* Added S7 objects for automatic column formats

# apa7 0.0.0.9000

* Initial development version
