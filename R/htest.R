# Hypothesis test tables ----

#' Format hypothesis tests in APA style
#'
#' Runs *t* tests, Wilcoxon tests, correlation tests, chi-square tests of
#' independence, Fisher's exact tests, McNemar's tests, one-way analyses of
#' variance, Kruskal--Wallis tests, Friedman tests, or robust tests of
#' trimmed means (Yuen's *t* tests and robust analyses of variance, from the
#' WRS2 package) on the variables in a data frame and makes a table with one
#' row per outcome variable: descriptive statistics, the test statistic, its
#' degrees of freedom, the *p*-value, and an effect size with its confidence
#' interval. Tests come from the stats package (e.g., [stats::t.test()]), and
#' effect sizes are computed from the data with the effectsize package (e.g.,
#' [effectsize::cohens_d()]).
#'
#' @param data data frame, a named list of data frames for the same tests in
#'   several studies (see **Several studies**), or test results already computed: an `htest`
#'   object from [stats::t.test()], [stats::wilcox.test()], [stats::cor.test()],
#'   [stats::chisq.test()], [stats::fisher.test()], [stats::mcnemar.test()],
#'   [stats::oneway.test()], [stats::kruskal.test()], or
#'   [stats::friedman.test()], or a list of such objects (named lists label
#'   the rows). Objects of different kinds give one table of different tests
#'   (see **Different tests in one table**). See **Test results**. Also
#'   Bayes factor tests from the BayesFactor package, or a list of them (see
#'   **Bayes factors**).
#' @param formula two-sided formula with outcome variables on the left and a
#'   grouping or predictor variable on the right. Several outcomes are joined
#'   with `+` (e.g., `mpg + hp ~ am`), and each gets its own row. For one-sample
#'   *t* tests and Wilcoxon signed-rank tests, use `1` on the right (e.g.,
#'   `mpg ~ 1`). For paired tests, put each pair of variables in `Pair()` with
#'   `1` on the right (e.g., `Pair(pre, post) ~ 1`, or
#'   `Pair(anx1, anx2) + Pair(dep1, dep2) ~ 1` for several pairs), as for
#'   McNemar's tests of paired categorical variables. For
#'   Friedman tests, put the conditions and the blocks (e.g., participants) on
#'   the right, separated by `|`, as in [stats::friedman.test()] (e.g.,
#'   `score ~ condition | id`, with one row per participant and condition).
#'
#'   Variables can be computed in the formula, as in `log(mpg) ~ am` or
#'   `mpg ~ cut(wt, 2)`. Put sums and other arithmetic with a constant in
#'   `I()` (e.g., `I(mpg + 1) ~ am`).
#'
#'   A list of formulas, named by test (e.g., `list(t = mpg + wt ~ am, chisq
#'   = vs ~ am, cor = mpg ~ hp)`), gives one table of different tests (see
#'   **Different tests in one table**). Unnamed formulas use `test`.
#' @param test type of test (default `"t"`):
#'
#'   * `"t"`: *t* test comparing the means of two groups (Welch's test unless
#'     `var_equal = TRUE`), a paired *t* test, or a one-sample *t* test
#'     comparing a mean with `mu`
#'   * `"wilcoxon"`: Wilcoxon rank-sum test comparing two groups, or a Wilcoxon
#'     signed-rank test of paired variables or of a variable compared with `mu`
#'   * `"cor"`: correlation test of each outcome with the variable on the right
#'   * `"chisq"`: chi-square test of independence of each outcome with the
#'     variable on the right
#'   * `"fisher"`: Fisher's exact test of independence of each outcome with
#'     the variable on the right ([stats::fisher.test()])
#'   * `"mcnemar"`: McNemar's test of the marginal homogeneity of two paired
#'     categorical variables, such as a yes-or-no answer before and after an
#'     intervention ([stats::mcnemar.test()]; `Pair(before, after) ~ 1`)
#'   * `"oneway"`: one-way analysis of variance comparing the means of two or
#'     more groups ([stats::oneway.test()]; Welch's test unless
#'     `var_equal = TRUE`)
#'   * `"kruskal"`: Kruskal--Wallis test comparing two or more groups
#'     ([stats::kruskal.test()])
#'   * `"friedman"`: Friedman test comparing two or more conditions measured
#'     in the same blocks ([stats::friedman.test()])
#'   * `"yuen"`: Yuen's *t* test comparing the trimmed means of two groups
#'     without assuming equal variances ([WRS2::yuen()]), or of two paired
#'     variables (`Pair()`, [WRS2::yuend()])
#'   * `"t1way"`: robust one-way analysis of variance comparing the trimmed
#'     means of two or more groups without assuming equal variances
#'     ([WRS2::t1way()])
#'   * `"rmanova"`: robust repeated-measures analysis of variance comparing
#'     the trimmed means of two or more conditions within blocks, written as
#'     for Friedman tests (`score ~ condition | id`; [WRS2::rmanova()])
#' @param effect_size effect size to display. If `NULL` (default), the effect
#'   size is Cohen's *d* (`"cohens_d"`) for *t* tests, the rank-biserial
#'   correlation (`"rank_biserial"`) for Wilcoxon tests, Cramér's *V*
#'   (`"cramers_v"`) for chi-square and Fisher's exact tests, Cohen's *g*
#'   (`"cohens_g"`) for McNemar's tests, \eqn{\eta^2}{eta-squared}
#'   (`"eta_squared"`) for one-way analyses of variance, rank
#'   \eqn{\epsilon^2}{epsilon-squared} (`"rank_epsilon_squared"`) for
#'   Kruskal--Wallis tests, and Kendall's *W* (`"kendalls_w"`) for Friedman
#'   tests. *t* tests can also show Hedges' *g* (`"hedges_g"`), chi-square
#'   tests can show \eqn{\phi}{phi} (`"phi"`, for 2 \eqn{\times}{x} 2 tables)
#'   or Cohen's *w* (`"cohens_w"`), Fisher's exact tests can show
#'   \eqn{\phi}{phi} or the odds ratio (`"oddsratio"`, for 2 \eqn{\times}{x} 2
#'   tables, from [effectsize::oddsratio()]), one-way analyses of variance can show
#'   \eqn{\omega^2}{omega-squared} (`"omega_squared"`) or
#'   \eqn{\epsilon^2}{epsilon-squared} (`"epsilon_squared"`) (the short
#'   names of [apa_anova()], `"eta"`, `"omega"`, and `"epsilon"`, also work),
#'   and
#'   Kruskal--Wallis tests can show rank \eqn{\eta^2}{eta-squared}
#'   (`"rank_eta_squared"`). Yuen's tests and robust one-way analyses of
#'   variance show the explanatory measure of effect size \eqn{\xi}{xi}
#'   (`"xi"`; Wilcox & Tian, 2011), and Yuen's tests of two independent
#'   groups can show the robust standardized difference *d*~R~ of Algina et
#'   al. (2005) (`"akp"`); robust repeated-measures analyses of variance have
#'   none. Use `"none"` for no effect size. Correlation
#'   tests show the correlation itself.
#'
#'   For paired *t* tests, Cohen's *d* is *d*~av~ (`"d_av"`), which divides the
#'   mean difference by the average of the two variables' standard deviations,
#'   so it is comparable to *d* for two independent groups. Other choices are
#'   *d*~z~ (`"d_z"`, divided by the standard deviation of the differences) and
#'   *d*~rm~ (`"d_rm"`, *d*~z~ corrected for the correlation between the
#'   variables), and Hedges' *g* versions with a small-sample correction
#'   (`"g_av"`, `"g_z"`, `"g_rm"`; `"hedges_g"` is `"g_av"`). These come from
#'   [effectsize::repeated_measures_d()].
#' @param ci confidence level of the effect size interval (for correlation
#'   tests, the interval of Pearson's *r*), default .95, or .90 with
#'   `equivalence` (see **Equivalence tests**). Intervals are two-sided.
#' @param var_equal if `TRUE`, two-group *t* tests assume equal variances
#'   (Student's *t* test), and Cohen's *d* uses the pooled standard deviation.
#'   If `FALSE` (default), Welch's *t* test is used, and Cohen's *d* uses the
#'   average of the two groups' variances. For one-way analyses of variance,
#'   `TRUE` gives the classic *F* test and `FALSE` (default) Welch's *F* test.
#' @param mu value that one-sample tests compare each variable with (for
#'   two-group tests, the hypothesized difference in location)
#' @param trim proportion of each end of the data trimmed for the robust tests
#'   (`"yuen"`, `"t1way"`, and `"rmanova"`) and their trimmed means, default
#'   .2 (20% trimmed means). It must be from 0 to less than .5.
#' @param method correlation coefficient: `"pearson"` (default), `"spearman"`,
#'   or `"kendall"`
#' @param descriptives if `TRUE` (default), the table shows each group's mean
#'   and standard deviation (*t* tests and one-way analyses of variance) or
#'   median (Wilcoxon, Kruskal--Wallis, and Friedman tests), trimmed mean
#'   (Yuen's tests and robust analyses of variance), or each
#'   variable's sample size (correlation, chi-square, and Fisher's exact
#'   tests) or number of pairs (McNemar's tests).
#' @param pair_labels for paired tests, labels of the first and second
#'   variable of each pair, used as the headings above their descriptive
#'   statistics (e.g., `c("Pretest", "Posttest")`). If `NULL` (default), the
#'   headings are the variable names when there is one pair, and "First" and
#'   "Second" otherwise.
#' @param format_variable_names if `TRUE` (default), code-like variable
#'   names are formatted with the `Parameter` column format (e.g.,
#'   `life_satisfaction` becomes "Life satisfaction"). Set to `FALSE` to show
#'   names without labels exactly as they are.
#' @param labels named character vector of variable labels, named by the
#'   variables (e.g., `c(bdi = "Depression")`), used as written in the rows,
#'   headings, and note. They are added to the default labels set with
#'   [apa7_defaults()] (`labels`, or the `labels` of `column_formats`), and
#'   replace them for the variables they name. Not used for `htest` objects.
#' @param starred columns to star with significant *p*-values (e.g., `"t"`).
#'   Default `NA` (none).
#' @param bolded columns to bold, if significant. Default `NA` (none).
#' @param column_formats column_formats object to format columns. If NULL, the
#'   default column_formats is used.
#' @param equivalence equivalence bounds of *t* tests and Pearson
#'   correlations: the smallest differences (or correlations) that would
#'   matter. A single number *x* means \eqn{-x} and \eqn{x}, and two numbers
#'   are the lower and upper bounds (e.g., `c(-1, 3)`). For different bounds
#'   for each outcome, use a list named by the outcomes (e.g.,
#'   `list(anxiety = 2, stress = c(-1, 3))`; pairs are named like
#'   `"pre vs. post"`). `NULL` (default) means no equivalence tests. See
#'   **Equivalence tests**.
#' @param equivalence_units units of the bounds of *t* tests: `"raw"`
#'   (default) for the units of the outcome, or `"sd"` for standard
#'   deviations (i.e., bounds of Cohen's *d*)
#' @param ... further arguments passed to the test function (e.g.,
#'   `alternative = "greater"`, or `correct = FALSE` for [stats::chisq.test()]
#'   and [stats::mcnemar.test()])
#'
#' @details
#' Each test uses the rows in which both the outcome and the grouping (or
#' predictor) variable are observed. For two-group tests, the grouping
#' variable must have exactly two observed values, and differences are the
#' first group (in factor level order) minus the second. Paired tests use the
#' rows in which both variables of the pair are observed, and differences are
#' the first variable minus the second.
#'
#' Effect sizes are computed from the data rather than from the test
#' statistic, so Cohen's *d* for Welch's test is exact rather than
#' approximated from *t*. The exception is one-way analyses of variance, whose
#' effect sizes come from *F* and its degrees of freedom (e.g.,
#' [effectsize::F_to_eta2()]): exact for the classic *F* test, and an
#' approximation for Welch's *F* test, which the note says.
#'
#' Kruskal--Wallis and one-way analyses of variance use the rows in which the
#' outcome and the grouping variable are observed, and each group's
#' descriptive statistics get a column. Friedman tests use the blocks observed
#' once in every condition (other blocks are dropped), and give an error if a
#' block has more than one value in a condition. With the version of
#' effectsize on CRAN at this writing (1.0.3), the confidence intervals of
#' rank \eqn{\epsilon^2}{epsilon-squared}, rank \eqn{\eta^2}{eta-squared},
#' and Kendall's *W* are bootstrapped, so set a seed (e.g., `set.seed(1)`)
#' for reproducible intervals.
#'
#' Robust tests of trimmed means come from the WRS2 package (Mair & Wilcox,
#' 2020). Yuen's *t* has the sign of the difference between the trimmed
#' means (the first group minus the second), as for [stats::t.test()]; WRS2
#' prints its absolute value. The confidence intervals of \eqn{\xi}{xi} and
#' *d*~R~ are percentile bootstrap intervals, and \eqn{\xi}{xi} for groups
#' of different sizes is computed from random subsamples of the larger group,
#' so set a seed (e.g., `set.seed(1)`) for reproducible values. WRS2 gives no
#' interval for \eqn{\xi}{xi} of paired variables. Robust repeated-measures
#' analyses of variance use the blocks observed once in every condition, as
#' Friedman tests do, and their degrees of freedom are adjusted for
#' departures from sphericity. These tests are two-sided.
#'
#' Fisher's exact tests have no test statistic, so the table shows the
#' *p*-value and the effect size. Tables larger than 2 \eqn{\times}{x} 2 get
#' a larger workspace (`workspace = 2e7`, as in [apa_chisq()]) unless `...`
#' sets it. The odds ratio is the odds of the outcome's first category (in
#' factor level order) in the first group divided by its odds in the second
#' group, with a Wald interval from [effectsize::oddsratio()]; it is the
#' sample odds ratio, not the conditional estimate that [stats::fisher.test()]
#' prints. McNemar's tests use the pairs in which both variables are
#' observed, and the two variables' categories are combined, so the table of
#' pairs is square. 2 \eqn{\times}{x} 2 tables use Edwards's continuity
#' correction unless `correct = FALSE`. Cohen's *g* is from
#' [effectsize::cohens_g()].
#'
#' Use [apa_note()] to write a table note that says which tests were done, how
#' the effect size was computed, and what the abbreviations stand for.
#'
#' @section Different tests in one table:
#' A list of formulas named by test, or a list of `htest` objects of different
#' kinds, gives one table with a row for each test, in the order given. Since
#' the kinds of tests report different statistics, the table has the same
#' columns for every test: the variable, the test (which names its
#' statistic, e.g., "Welch's *t*" or "\eqn{\chi^2}{chi-square}"), the
#' statistic, its degrees of freedom, the *p*-value, the effect size (named in
#' each row), its value, and its confidence interval. Correlations show the
#' correlation with its degrees of freedom rather than their *t* statistic,
#' *F* tests show both of their degrees of freedom (e.g., "2, 37.74"), and
#' Wilcoxon and Fisher's exact tests have no degrees of freedom (and Fisher's
#' exact tests no statistic). Descriptive statistics
#' differ by kind, so they are left out; use [apa_descriptives()], or a table
#' of one kind of test, for them.
#'
#' The numbers are those of the tables of one kind of test. `effect_size`
#' applies to the tests it concerns (e.g., `"hedges_g"` to *t* tests), and the
#' others show their default effect size. Other arguments (e.g., `ci`,
#' `labels`, and those passed to the tests in `...`) apply to every test.
#' Stars and bold (`starred` and `bolded`) can be added to `"p"`,
#' `"Statistic"`, or `"Value"`. [apa_note()] combines the sentences of each
#' kind of test.
#'
#' @section Test results:
#' `htest` objects keep the test statistic, its degrees of freedom, and the
#' *p*-value, but not the data, so `formula` and the arguments that control
#' the tests are not used, and effect sizes are computed from what the
#' objects keep:
#'
#' * One-sample and paired *t* tests: Cohen's *d* (*d*~z~ for paired tests)
#'   is exactly \eqn{t/\sqrt{n}}{t / sqrt(n)}, with an exact interval from the
#'   noncentral *t* distribution.
#' * Two-sample *t* tests: Cohen's *d* is approximated as
#'   \eqn{2t/\sqrt{df}}{2t / sqrt(df)} ([effectsize::t_to_d()]), which assumes
#'   groups of equal size, and the note says so. For exact values, give
#'   `apa_htest()` the data instead.
#' * Correlation tests: the correlation and, for Pearson's *r*, its interval
#'   and the sample size.
#' * Chi-square tests of independence: Cramér's *V*, \eqn{\phi}{phi}, or
#'   Cohen's *w*, computed from the observed table that the object keeps.
#' * One-way analyses of variance ([stats::oneway.test()]):
#'   \eqn{\eta^2}{eta-squared}, \eqn{\omega^2}{omega-squared}, or
#'   \eqn{\epsilon^2}{epsilon-squared} from *F* and its degrees of freedom, as
#'   for data.
#' * Wilcoxon, Kruskal--Wallis, Friedman, Fisher's exact, McNemar's, and
#'   chi-square goodness-of-fit tests: no effect size, because the objects do
#'   not keep the sample sizes.
#'
#' The rows are labeled by the list's names or, if unnamed, by the objects'
#' data names (e.g., "mpg by am"). The table has no descriptive statistics.
#'
#' @section Several studies:
#' A named list of data frames (e.g., `list("Study 1" = d1, "Study 2" = d2)`, or
#' `split(d, d$study)`) runs the tests of `formula` in each of them. With several
#' outcomes, each study is a heading over its tests. With one outcome, each study
#' has a row. The note gives the sample size of each study: the cases in the
#' tests, or their range if the tests of a study have different cases. An outcome
#' that a study does not have is left out of that study, with a message. The two
#' groups of a test must be the same in every study, and are in the order that
#' they have in the first. For odds ratios, so are the categories of the
#' outcomes. For [apa_text()], name the study and the outcome (e.g.,
#' `c("Study 1", "trust")`), or only the study if there is one outcome.
#' @section Bayes factors:
#' Results of [BayesFactor::ttestBF()] (independent groups, one sample, or
#' paired), [BayesFactor::correlationBF()], [BayesFactor::proportionBF()],
#' and [BayesFactor::contingencyTableBF()], or a list of results of one of
#' these kinds, give a table with a row for each test: the posterior median
#' of the effect (the standardized effect size \eqn{\delta}{delta}, the
#' correlation \eqn{\rho}{rho}, or the proportion), its equal-tailed credible
#' interval (`ci`), and the Bayes factor of the alternative over the null
#' hypothesis (BF~10~). Contingency tables show only the Bayes factor. The
#' posterior is summarized from 100,000 draws, which are the same each time, so
#' there is no need to set a seed. [apa_note()] names the prior and its scale,
#' and the sampling plan of contingency tables, and says when the alternative is
#' an interval (`nullInterval`), such as a one-sided alternative. The interval's
#' Bayes factor is shown, or that of its complement if you give only the second
#' result (e.g., `bf[2]`). Rows are labeled by the list's
#' names (or `labels`), by the object's name, or "Test 1", "Test 2", and so on.
#' Arguments that choose or change a test (e.g., `mu`) are ignored, with a
#' warning, because the tests are already computed. Results that
#' compare several models (e.g., [BayesFactor::anovaBF()] and
#' [BayesFactor::regressionBF()]) give an error; for Bayesian regression and
#' ANOVA tables, fit the model with rstanarm or brms and use
#' [apa_parameters()].
#' @section Equivalence tests:
#' A nonsignificant *t* test does not show that two means are about the same.
#' With `equivalence`, the table adds a test of whether the difference is
#' smaller than you consider important: two one-sided *t* tests (Schuirmann,
#' 1987; Lakens, 2017), of whether the difference is above the lower bound and
#' below the upper bound. The column *p*~equiv~ has the larger of their two
#' *p*-values, so a small value supports equivalence. The usual test stays in
#' the table. There are no default bounds, because what is too small to matter
#' depends on the outcome. Choose the bounds before seeing the data.
#'
#' The mean difference and its interval take the place of Cohen's *d* and its
#' interval. By default, the interval is a 90% interval, which is inside the
#' bounds exactly when *p*~equiv~ is less than .05. Cohen's *d* (without an
#' interval) is added if you give `effect_size`.
#'
#' With `equivalence_units = "sd"`, the bounds are multiplied by the standard
#' deviation that Cohen's *d* uses (for paired tests, that of `effect_size`:
#' `"d_av"`, the default, `"d_z"`, or `"d_rm"`), and the table shows Cohen's
#' *d* with the interval of the mean difference divided by that standard
#' deviation. These tests are approximate, because the standard deviation is
#' estimated from the data.
#'
#' One-sample tests compare the difference between the mean and `mu` with the
#' bounds. Pearson correlations are compared with bounds that are
#' correlations, with Fisher's *z*. `htest` objects from [stats::t.test()] and
#' [stats::cor.test()] work with `"raw"` bounds. Other tests, one-sided tests,
#' and tables of different kinds of tests have no equivalence tests.
#'
#' @references
#' Algina, J., Keselman, H. J., & Penfield, R. D. (2005). An alternative to
#' Cohen's standardized mean difference effect size: A robust parameter and
#' confidence interval in the two independent groups case. *Psychological
#' Methods, 10*(3), 317--328. \doi{10.1037/1082-989X.10.3.317}
#'
#' Lakens, D. (2013). Calculating and reporting effect sizes to facilitate
#' cumulative science: A practical primer for *t*-tests and ANOVAs. *Frontiers
#' in Psychology, 4*, Article 863. \doi{10.3389/fpsyg.2013.00863}
#'
#' Lakens, D. (2017). Equivalence tests: A practical primer for *t* tests,
#' correlations, and meta-analyses. *Social Psychological and Personality
#' Science, 8*(4), 355--362. \doi{10.1177/1948550617697177}
#'
#' Ly, A., Verhagen, J., & Wagenmakers, E.-J. (2016). Harold Jeffreys's
#' default Bayes factor hypothesis tests: Explanation, extension, and
#' application in psychology. *Journal of Mathematical Psychology, 72*,
#' 19--32. \doi{10.1016/j.jmp.2015.06.004}
#'
#' Mair, P., & Wilcox, R. (2020). Robust statistical methods in R using the
#' WRS2 package. *Behavior Research Methods, 52*(2), 464--488.
#' \doi{10.3758/s13428-019-01246-w}
#'
#' Morey, R. D., & Rouder, J. N. (2026). *BayesFactor: Computation of Bayes
#' factors for common designs* (Version 0.9.12-4.8) \[Computer software\].
#' <https://richarddmorey.github.io/BayesFactor/>
#'
#' Rouder, J. N., Speckman, P. L., Sun, D., Morey, R. D., & Iverson, G.
#' (2009). Bayesian *t* tests for accepting and rejecting the null
#' hypothesis. *Psychonomic Bulletin & Review, 16*(2), 225--237.
#' \doi{10.3758/PBR.16.2.225}
#'
#' Schuirmann, D. J. (1987). A comparison of the two one-sided tests procedure
#' and the power approach for assessing the equivalence of average
#' bioavailability. *Journal of Pharmacokinetics and Biopharmaceutics, 15*(6),
#' 657--680. \doi{10.1007/BF01068419}
#'
#' Wilcox, R. R., & Tian, T. S. (2011). Measuring effect size: A robust
#' heteroscedastic approach for two or more groups. *Journal of Applied
#' Statistics, 38*(7), 1359--1368. \doi{10.1080/02664763.2010.498507}
#'
#' Yuen, K. K. (1974). The two-sample trimmed *t* for unequal population
#' variances. *Biometrika, 61*(1), 165--170. \doi{10.1093/biomet/61.1.165}
#' @return `apa7_tbl` (tibble)
#' @export
#'
#' @examples
#' # Welch's t tests with Cohen's d
#' d <- mtcars
#' d$am <- factor(d$am, labels = c("Automatic", "Manual"))
#' apa_htest(d, mpg + hp + qsec ~ am)
#'
#' # Student's t test with Hedges' g
#' apa_htest(d, mpg ~ am, var_equal = TRUE, effect_size = "hedges_g")
#'
#' # One-sample t test
#' apa_htest(d, mpg ~ 1, mu = 20)
#'
#' # Paired t test with d_av
#' d_sleep <- data.frame(drug1 = sleep$extra[1:10], drug2 = sleep$extra[11:20])
#' apa_htest(d_sleep, Pair(drug1, drug2) ~ 1)
#'
#' # Equivalence test: Do the means differ by less than 3 seconds?
#' apa_htest(d, qsec ~ am, equivalence = 3)
#'
#' # Wilcoxon rank-sum tests with rank-biserial correlations
#' apa_htest(d, mpg + hp ~ am, test = "wilcoxon", exact = FALSE)
#'
#' # Correlation tests
#' apa_htest(d, mpg + hp + qsec ~ wt, test = "cor")
#'
#' # Welch's one-way analyses of variance and Kruskal-Wallis tests
#' d_tooth <- ToothGrowth
#' d_tooth$dose <- factor(d_tooth$dose, labels = c("Low", "Medium", "High"))
#' apa_htest(d_tooth, len ~ dose, test = "oneway")
#' set.seed(1)
#' apa_htest(d_tooth, len ~ dose, test = "kruskal")
#'
#' # Friedman test of repeated measures (one row per participant and
#' # condition)
#' d_rm <- data.frame(
#'   id = rep(1:8, times = 3),
#'   condition = factor(
#'     rep(c("Quiet", "Music", "Noise"), each = 8),
#'     levels = c("Quiet", "Music", "Noise")
#'   ),
#'   recall = c(12, 15, 11, 14, 13, 16, 12, 14, 11, 16, 10, 12, 14, 13, 11,
#'     13, 9, 13, 8, 10, 10, 15, 9, 11)
#' )
#' apa_htest(d_rm, recall ~ condition | id, test = "friedman")
#'
#' # Robust tests of 20% trimmed means (WRS2)
#' \donttest{
#' if (requireNamespace("WRS2", quietly = TRUE)) {
#'   set.seed(1)
#'   apa_htest(d, mpg + hp ~ am, test = "yuen")
#'   apa_htest(d_tooth, len ~ dose, test = "t1way")
#'   apa_htest(d_rm, recall ~ condition | id, test = "rmanova")
#' }
#' }
#'
#' # Chi-square tests of independence with Cramer's V
#' d$cyl <- factor(d$cyl)
#' d$vs <- factor(d$vs, labels = c("V-shaped", "Straight"))
#' tbl <- apa_htest(d, cyl + vs ~ am, test = "chisq")
#' tbl
#' apa_note(tbl)
#'
#' # Fisher's exact tests with odds ratios
#' apa_htest(d, vs ~ am, test = "fisher", effect_size = "oddsratio")
#'
#' # McNemar's test of paired yes-or-no answers
#' d_vote <- data.frame(
#'   before = factor(rep(c("Yes", "No", "Yes", "No"), times = c(30, 12, 4, 26))),
#'   after = factor(rep(c("Yes", "Yes", "No", "No"), times = c(30, 12, 4, 26)))
#' )
#' apa_htest(d_vote, Pair(before, after) ~ 1, test = "mcnemar")
#'
#' # Test results already computed
#' apa_htest(t.test(mpg ~ am, data = d))
#' apa_htest(list(
#'   Weight = cor.test(d$mpg, d$wt),
#'   Displacement = cor.test(d$mpg, d$disp)
#' ))
#'
#' # Different tests in one table
#' tbl_mixed <- apa_htest(d, list(
#'   t = mpg + qsec ~ am,
#'   chisq = vs ~ am,
#'   cor = mpg ~ wt
#' ))
#' tbl_mixed
#' apa_note(tbl_mixed)
#'
#' # Bayes factors
#' \donttest{
#' if (requireNamespace("BayesFactor", quietly = TRUE)) {
#'   set.seed(1)
#'   apa_htest(list(
#'     Weight = BayesFactor::correlationBF(d$mpg, d$wt),
#'     Displacement = BayesFactor::correlationBF(d$mpg, d$disp)
#'   ))
#' }
#' }
apa_htest <- function(
  data,
  formula,
  test = c("t", "wilcoxon", "cor", "chisq", "fisher", "mcnemar", "kruskal", "oneway", "friedman", "yuen", "t1way", "rmanova"),
  effect_size = NULL,
  ci = getOption("apa7.ci", .95),
  var_equal = FALSE,
  mu = 0,
  trim = 0.2,
  method = c("pearson", "spearman", "kendall"),
  descriptives = TRUE,
  pair_labels = NULL,
  format_variable_names = TRUE,
  labels = NULL,
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  equivalence = NULL,
  equivalence_units = c("raw", "sd"),
  ...
) {
  check_unknown_arguments(...names(), "apa_htest")
  if ("subset" %in% ...names()) {
    cli::cli_abort(c(
      "{.fn apa_htest} has no argument {.arg subset}.",
      i = "Give it only the rows to use (e.g., {.code apa_htest(data[data$age > 17, ], ...)})."
    ))
  }
  equivalence_units <- match.arg(equivalence_units)
  # The interval that corresponds to an equivalence test at .05
  if (!is.null(equivalence) && missing(ci)) {
    ci <- 0.9
  }
  # Bayes factor tests from the BayesFactor package
  if (is_bayes_factor_input(data)) {
    if (!is.null(equivalence)) {
      check_equivalence_test("bayes")
    }
    if (!is.numeric(ci) || length(ci) != 1 || is.na(ci) || ci <= 0 || ci >= 1) {
      cli::cli_abort("{.arg ci} must be a number between 0 and 1.")
    }
    ignored <- c(
      formula = !missing(formula), test = !missing(test), effect_size = !is.null(effect_size),
      var_equal = !missing(var_equal), mu = !missing(mu), trim = !missing(trim),
      method = !missing(method), pair_labels = !is.null(pair_labels)
    )
    if (any(ignored)) {
      cli::cli_warn(c(
        "{.arg {names(ignored)[ignored]}} {?is/are} ignored for Bayes factors, which are already computed.",
        i = "Choose the test when you compute them (e.g., {.code BayesFactor::ttestBF(x, mu = 5)})."
      ))
    }
    local_call_labels(labels, column_formats)
    return(bayes_factor_table(
      data,
      # A single object is labeled by its name
      data_label = if (is.name(substitute(data))) deparse1(substitute(data)),
      ci = ci,
      starred = starred,
      bolded = bolded,
      column_formats = column_formats
    ))
  }
  # Test results that were already computed
  if (inherits(data, "htest") || is_htest_list(data)) {
    tests <- if (inherits(data, "htest")) list(data) else data
    kinds <- vapply(tests, htest_kind, character(1), call = rlang::current_env())
    # Different kinds of tests are stacked in one table
    if (length(unique(kinds)) > 1) {
      check_equivalence_one_kind(equivalence)
      return(htest_stack_objects(tests, kinds, effect_size, ci, starred, bolded, column_formats))
    }
    return(htest_from_objects(
      data,
      effect_size = effect_size,
      ci = ci,
      starred = starred,
      bolded = bolded,
      column_formats = column_formats,
      equivalence = equivalence,
      equivalence_units = equivalence_units
    ))
  }
  test <- match.arg(test)
  method <- match.arg(method)

  # The same tests in several studies
  if (is_study_list(data)) {
    return(htest_studies(
      data,
      if (!missing(formula)) formula,
      args = c(
        list(
          test = test,
          effect_size = effect_size,
          ci = ci,
          var_equal = var_equal,
          mu = mu,
          trim = trim,
          method = method,
          descriptives = descriptives,
          pair_labels = pair_labels,
          format_variable_names = format_variable_names,
          labels = labels,
          starred = starred,
          bolded = bolded,
          column_formats = column_formats,
          equivalence = equivalence,
          equivalence_units = equivalence_units
        ),
        list(...)
      )
    ))
  }
  if (!is.data.frame(data)) {
    cli::cli_abort("{.arg data} must be a data frame, not {.obj_type_friendly {data}}.")
  }
  # A list of formulas, one for each kind of test, gives one stacked table
  if (is.list(formula) && !inherits(formula, "formula")) {
    check_equivalence_one_kind(equivalence)
    return(htest_stack_formulas(
      data,
      formula,
      test = test,
      effect_size = effect_size,
      args = c(
        list(
          ci = ci,
          var_equal = var_equal,
          mu = mu,
          trim = trim,
          method = method,
          descriptives = FALSE,
          pair_labels = pair_labels,
          format_variable_names = format_variable_names,
          labels = labels,
          starred = starred,
          bolded = bolded,
          column_formats = column_formats
        ),
        list(...)
      )
    ))
  }
  if (!inherits(formula, "formula") || length(formula) != 3) {
    cli::cli_abort(c(
      "{.arg formula} must be a two-sided formula.",
      i = "For example, {.code mpg ~ am}, {.code mpg + hp ~ am}, or {.code mpg ~ 1}."
    ))
  }
  if (!is.numeric(ci) || length(ci) != 1 || is.na(ci) || ci <= 0 || ci >= 1) {
    cli::cli_abort("{.arg ci} must be a number between 0 and 1.")
  }
  if (!is.numeric(trim) || length(trim) != 1 || is.na(trim) || trim < 0 || trim >= 0.5) {
    cli::cli_abort("{.arg trim} must be a proportion from 0 to less than .5.")
  }
  if (test %in% c("yuen", "t1way", "rmanova")) {
    rlang::check_installed("WRS2", reason = "for robust tests of trimmed means.")
  }

  # Terms such as log(y) become columns
  computed <- formula_columns(data, formula)
  data <- computed$data
  formula <- computed$formula
  outcomes <- htest_outcomes(formula[[2]])
  # Friedman tests take conditions and blocks: y ~ condition | id
  rhs <- formula[[3]]
  block <- NULL
  if (test %in% c("friedman", "rmanova")) {
    is_bar <- is.call(rhs) && identical(rhs[[1]], as.name("|")) && length(rhs) == 3
    if (!is_bar || length(all.vars(rhs[[2]])) != 1 || length(all.vars(rhs[[3]])) != 1) {
      cli::cli_abort(c(
        "{if (test == \"friedman\") \"Friedman tests\" else \"Robust repeated-measures analyses of variance\"} need the conditions and the blocks on the right side of {.arg formula}.",
        i = "For example, {.code score ~ condition | id}, with one row per block and condition."
      ))
    }
    block <- all.vars(rhs[[3]])
    rhs <- rhs[[2]]
  }
  predictor <- all.vars(rhs)
  if (length(predictor) > 1) {
    cli::cli_abort(c(
      "{.arg formula} can have only one variable on the right.",
      i = "To test several outcomes, put them on the left (e.g., {.code y1 + y2 ~ group})."
    ))
  }
  paired <- is.list(outcomes)
  if (paired) {
    if (length(predictor) > 0) {
      cli::cli_abort(c(
        "Paired tests need {.code 1} on the right side of {.arg formula}.",
        i = "For example, {.code Pair(pre, post) ~ 1}."
      ))
    }
    if (!(test %in% c("t", "wilcoxon", "mcnemar", "yuen"))) {
      cli::cli_abort(
        "{.fn Pair} works only with {.code test = \"t\"}, {.code test = \"wilcoxon\"}, {.code test = \"mcnemar\"}, or {.code test = \"yuen\"}."
      )
    }
  } else if (test == "mcnemar") {
    cli::cli_abort(c(
      "McNemar's tests compare two paired variables, each pair in {.fn Pair} with {.code 1} on the right side of {.arg formula}.",
      i = "For example, {.code Pair(before, after) ~ 1}."
    ))
  }
  one_sample <- !paired && length(predictor) == 0
  if (one_sample && !(test %in% c("t", "wilcoxon"))) {
    cli::cli_abort(
      "{.code test = \"{test}\"} needs a variable on the right side of {.arg formula}."
    )
  }
  missing_vars <- setdiff(c(unlist(outcomes), predictor, block), colnames(data))
  if (length(missing_vars) > 0) {
    cli::cli_abort("{.arg data} has no {cli::qty(missing_vars)} column{?s} {.val {missing_vars}}.")
  }

  bounds <- NULL
  if (!is.null(equivalence)) {
    check_equivalence_test(
      test,
      equivalence_units,
      method = method,
      effect_size = effect_size,
      alternative = list(...)$alternative %||% "two.sided"
    )
    check_equivalence_mu(mu, one_sample)
    bounds <- equivalence_bounds(
      equivalence,
      vapply(outcomes, paste, character(1), collapse = " vs. "),
      correlation = test == "cor"
    )
    # The mean difference takes the place of the effect size
    if (equivalence_units == "raw" && is.null(effect_size)) {
      effect_size <- "none"
    }
  }
  effect_size <- htest_effect_size(test, effect_size, paired)

  if (is.null(column_formats)) {
    column_formats <- the$column_formats
  }

  # Two-group tests share the groups of the grouping variable, and paired
  # tests label the first and second variable of each pair
  # Variables are named by their labels (FMT-9) or formatted names
  labels <- resolve_labels(labels, column_formats, data = data)
  name_formatter <- \(v) {
    display_names(
      v,
      labels,
      format = format_variable_names,
      formatter = column_formats$Parameter@formatter,
      terms = computed$terms
    )
  }
  groups <- NULL
  if (paired) {
    groups <- htest_pair_labels(pair_labels, outcomes, name_formatter)
  } else if (!one_sample && test %in% c("t", "wilcoxon", "yuen")) {
    groups <- htest_groups(data[[predictor]], predictor, call = rlang::current_env())
  } else if (test %in% c("kruskal", "oneway", "friedman", "t1way", "rmanova")) {
    groups <- htest_groups(data[[predictor]], predictor, several = TRUE, call = rlang::current_env())
  }

  # Errors name the user's call (CODE-2), so lapply() rather than purrr::map(),
  # which would wrap them
  user_call <- rlang::current_env()
  # Adds the equivalence test, if any, to the row of a test
  with_equivalence <- function(row, v, values) {
    test_result <- attr(row, "test")
    attr(row, "test") <- NULL
    if (is.null(bounds)) {
      return(row)
    }
    add_equivalence(
      row,
      test_result,
      bounds[[match(list(v), as.list(outcomes))]],
      sd = if (equivalence_units == "sd") equivalence_sd(values(), effect_size, var_equal),
      ci = ci
    )
  }
  rows <- lapply(outcomes, \(v) {
    if (paired) {
      row <- with_outcome_name(name = paste(v, collapse = " - "), y = numeric_difference(data, v), call = user_call, expr = switch(
        test,
        t = htest_t_paired(data[[v[1]]], data[[v[2]]], v, mu, effect_size, ci, ..., call = user_call),
        wilcoxon = htest_wilcoxon_paired(data[[v[1]]], data[[v[2]]], v, mu, effect_size, ci, ..., call = user_call),
        mcnemar = htest_mcnemar(data[[v[1]]], data[[v[2]]], v, effect_size, ci, ..., call = user_call),
        yuen = htest_yuen_paired(data[[v[1]]], data[[v[2]]], v, trim, effect_size, ci, ..., call = user_call)
      ))
      row <- with_equivalence(row, v, \() htest_pairs(data[[v[1]]], data[[v[2]]], v, "t", call = user_call))
      row$Parameter <- paste(name_formatter(v[1]), "vs.", name_formatter(v[2]))
      return(row)
    }
    y <- data[[v]]
    x <- if (one_sample) NULL else data[[predictor]]
    row <- with_outcome_name(name = v, y = y, x = if (!is.null(groups)) x, call = user_call, expr = switch(
      test,
      t = htest_t(y, x, groups, v, var_equal, mu, effect_size, ci, ..., call = user_call),
      wilcoxon = htest_wilcoxon(y, x, groups, v, mu, effect_size, ci, ..., call = user_call),
      cor = htest_cor(y, x, v, method, ci, ..., call = user_call),
      chisq = htest_chisq(y, x, v, effect_size, ci, ..., call = user_call),
      fisher = htest_fisher(y, x, v, effect_size, ci, ..., call = user_call),
      kruskal = htest_kruskal(y, x, groups, v, effect_size, ci, ..., call = user_call),
      oneway = htest_oneway(y, x, groups, v, var_equal, effect_size, ci, ..., call = user_call),
      friedman = htest_friedman(y, x, data[[block]], groups, v, block, effect_size, ci, ..., call = user_call),
      yuen = htest_yuen(y, x, groups, v, trim, effect_size, ci, ..., call = user_call),
      t1way = htest_t1way(y, x, groups, v, trim, effect_size, ci, ..., call = user_call),
      rmanova = htest_rmanova(y, x, data[[block]], groups, v, block, trim, ..., call = user_call)
    ))
    row <- with_equivalence(row, v, \() if (one_sample) list(y) else htest_split(y, x, groups))
    row$Parameter <- name_formatter(v)
    row
  })
  method_names <- unique(purrr::map_chr(rows, \(r) attr(r, "method")))
  alternative <- unique(purrr::map_chr(rows, \(r) attr(r, "alternative")))
  d <- dplyr::bind_rows(rows)
  d <- dplyr::relocate(d, "Parameter")

  parts <- list(
    test = test,
    ci = ci,
    descriptives = descriptives,
    starred = starred,
    bolded = bolded,
    column_formats = column_formats,
    groups = groups,
    # An odds ratio depends on the order of the categories
    categories = if (test == "fisher" && effect_size == "oddsratio") {
      lapply(data[c(predictor, outcomes)], observed_levels)
    },
    outcomes = outcomes,
    names = vapply(outcomes, paste, character(1), collapse = " vs. "),
    n = htest_n(data, outcomes, predictor, block, groups),
    one_sample = one_sample,
    paired = paired,
    var_equal = var_equal,
    mu = mu,
    trim = trim,
    method = method,
    method_names = method_names,
    alternative = alternative,
    predictor_name = predictor,
    predictor = if (one_sample || paired) NULL else name_formatter(predictor),
    block = if (!is.null(block)) name_formatter(block),
    pair = if (paired && length(outcomes) == 1) name_formatter(outcomes[[1]]),
    bounds = bounds,
    equivalence_units = equivalence_units,
    name_formatter = name_formatter
  )
  # (The tests of several studies go in one table)
  if (isTRUE(the$htest_keep_parts)) {
    return(list(d = d, parts = parts))
  }
  one_kind_table(d, parts)
}

#' Table of tests of one kind
#' @param d one row per test, with `Parameter` first
#' @param parts list of what the table and its note need, from `apa_htest()`
#' @param studies for several studies, a list with `labels` and `n` (text) of
#'   the studies, `study` (the study of each row of `d`), and `outcome` (the
#'   label of the outcome if there is only one, and otherwise `NULL`)
#' @keywords internal
#' @noRd
one_kind_table <- function(d, parts, studies = NULL) {
  column_formats <- parts$column_formats
  if (!is.null(parts$bounds) && parts$one_sample) {
    column_formats <- one_sample_difference(column_formats, parts$mu)
  }
  tested <- d
  heading <- NULL
  names <- parts$names
  if (!is.null(studies)) {
    if (is.null(studies$outcome)) {
      # Each study is a heading over its tests
      place <- unlist(lapply(unique(studies$study), \(i) c(NA, which(studies$study == i))))
      heading <- studies$labels[unique(studies$study)][cumsum(is.na(place))]
      d <- d[place, ]
      d$Parameter <- ifelse(is.na(place), heading, paste0("\u2003", d$Parameter))
      names <- ifelse(is.na(place), heading, names[place])
    } else {
      d$Parameter <- studies$labels[studies$study]
      names <- d$Parameter
      column_formats$Parameter@header <- "Study"
      column_formats$Parameter@latex <- "Study"
    }
  }
  formatted <- htest_format(
    d,
    test = parts$test,
    ci = parts$ci,
    descriptives = parts$descriptives,
    starred = parts$starred,
    bolded = parts$bolded,
    column_formats = column_formats,
    groups = parts$groups,
    names = names,
    heading = heading
  )
  d_new <- formatted$data
  es_col <- formatted$noted_es
  cf <- formatted$cf

  record <- attr(d_new, "apa_note", exact = TRUE)
  bounded <- !duplicated(tested$Parameter)
  attr(d_new, "apa_note") <- htest_note_record(
    test = parts$test,
    n_tests = nrow(tested),
    one_sample = parts$one_sample,
    paired = parts$paired,
    var_equal = parts$var_equal,
    mu = parts$mu,
    trim = parts$trim,
    method = parts$method,
    method_names = parts$method_names,
    alternative = parts$alternative,
    effect_size = es_col,
    effect_size_header = if (!is.null(es_col)) cf[[es_col]]@header,
    predictor = parts$predictor,
    block = parts$block,
    pair = parts$pair,
    abbreviations = htest_trimmed_abbreviation(record$abbreviations, parts$trim),
    starred = record$starred,
    bolded = record$bolded,
    equivalence = if (!is.null(parts$bounds)) {
      list(
        bounds = parts$bounds[bounded],
        names = tested$Parameter[bounded],
        units = if (parts$test == "cor") "r" else parts$equivalence_units,
        header = cf$p_equivalence@header
      )
    },
    studies = if (!is.null(studies)) studies[c("labels", "n", "outcome")],
    n = if (is.null(studies)) unname(parts$n)
  )
  if (isTRUE(the$htest_keep_raw)) {
    attr(d_new, "apa7_htest_raw") <- htest_raw(
      d,
      htest_formula_kind(parts$test, parts$paired, parts$one_sample, parts$var_equal, parts$method),
      formatted,
      attr(d_new, "apa_note", exact = TRUE)
    )
  }
  as_apa7_tbl(labels_formatted(d_new))
}

# Table formats and effect sizes ----

#' Formats and columns of a hypothesis test table
#'
#' @param d one row per test, with `Parameter` first
#' @param names original names of the variables tested, for `apa_text()`
#' @param heading the heading above each row, if any
#' @returns list with the formatted table (`data`), the column formats
#'   (`cf`), the effect size column (`es_col`, or NULL), and its header
#'   (`es_header`, or NULL)
#' @keywords internal
#' @noRd
htest_format <- function(
  d,
  test,
  ci,
  descriptives,
  starred,
  bolded,
  column_formats,
  groups = NULL,
  names = NULL,
  heading = NULL
) {
  # Columns and their formats
  es_cols <- intersect(htest_es_columns, colnames(d))
  es_col <- es_cols[1]
  # With an equivalence test, an effect size can follow the mean difference,
  # whose interval the table shows
  noted_es <- setdiff(es_cols, "Mean_difference")
  cf <- column_formats
  cf <- htest_group_formats(cf, groups)
  # Row labels are already formatted (e.g., "Pre vs. Post")
  cf$Parameter@formatter <- \(x, ...) x

  # F tests have two degrees of freedom
  if (test %in% c("oneway", "t1way", "rmanova")) {
    cf$df@header <- "*df*~1~"
    cf$df@latex <- "$df_1$"
    cf$df_error@header <- "*df*~2~"
    cf$df_error@latex <- "$df_2$"
  }
  if (test == "cor") {
    es_col <- intersect(c("r", "rho", "tau"), colnames(d))[1]
    if (!is.null(cf$tau)) {
      cf$tau@abbreviation <- "Kendall's rank correlation"
    }
  }
  # Bounded effect sizes have no leading zero, and exact values such as -1
  # keep their decimals (-1.00)
  if (!is.na(es_col) && es_col %in% htest_bounded_es && !is.null(cf[[es_col]])) {
    cf[[es_col]]@formatter <- \(x, accuracy = the$accuracy, ...) {
      align_chr(x, accuracy = accuracy, trim_leading_zeros = TRUE, format_integers = TRUE)
    }
  } else if (!is.na(es_col) && es_col == "Odds_ratio" && !is.null(cf[[es_col]])) {
    # Whole odds ratios keep their decimals (2.00)
    cf[[es_col]]@formatter <- \(x, accuracy = the$accuracy, ...) {
      align_chr(x, accuracy = accuracy, format_integers = TRUE)
    }
  }

  if (!is.na(es_col) && "CI_low" %in% colnames(d)) {
    d$CI <- ci
    if (!is.null(cf$CI)) {
      # Bounded effect sizes have no leading zero
      if (es_col %in% htest_bounded_es) {
        cf <- es_ci_format(cf)
      }
      es_header <- if (is.null(cf[[es_col]])) es_col else cf[[es_col]]@header
      cf$CI@abbreviation <- c(CI = paste0("confidence interval for ", es_header))
    }
  }

  descriptive_cols <- grep("^(M|SD|Mdn|Mt)(_[0-9]+)?$|^n$|^N$", colnames(d), value = TRUE)
  if (!isTRUE(descriptives)) {
    descriptive_cols <- character(0)
  }
  stat_cols <- intersect(c("t", "W", "V", "Chi2", "F"), colnames(d))
  df_cols <- intersect(c("df", "df_error"), colnames(d))
  htest_parameters <- c(
    "Parameter",
    descriptive_cols,
    if (test == "cor") c(es_col, "CI"),
    stat_cols,
    df_cols,
    "p",
    if ("Mean_difference" %in% es_cols) noted_es,
    if (test != "cor" && !is.na(es_col)) c(es_col, "CI"),
    if ("p_equivalence" %in% colnames(d)) "p_equivalence"
  )
  htest_parameters <- unique(htest_parameters[!is.na(htest_parameters)])

  d_new <- format_apa_parameters(
    d,
    predictor_parameters = htest_parameters,
    starred = starred,
    bolded = bolded,
    column_formats = cf,
    t_with_df = TRUE,
    text = list(
      kind = if (test == "cor") "correlation" else "htest",
      effect_size = if (is.na(es_col)) NULL else es_col,
      names = names,
      heading = heading
    )
  )

  list(
    data = d_new,
    cf = cf,
    es_col = if (is.na(es_col)) NULL else es_col,
    noted_es = if (test == "cor") es_col else if (length(noted_es) > 0) noted_es[1],
    es_header = if (is.na(es_col) || is.null(cf[[es_col]])) NULL else cf[[es_col]]@header
  )
}

#' Effect sizes between -1 and 1
#' @keywords internal
#' @noRd
htest_bounded_es <- c(
  "r",
  "rho",
  "tau",
  "r_rank_biserial",
  "Cramers_v",
  "phi",
  "rank_epsilon_squared",
  "rank_eta_squared",
  "Kendalls_W",
  "Eta2",
  "Omega2",
  "Epsilon2",
  "Cohens_g",
  "Xi"
)

#' Effect size columns from effectsize
#' @keywords internal
#' @noRd
htest_es_columns <- c(
  # Of equivalence tests
  "Mean_difference",
  "Cohens_d",
  "Hedges_g",
  "d_av",
  "d_z",
  "d_rm",
  "g_av",
  "g_z",
  "g_rm",
  "r_rank_biserial",
  "Cramers_v",
  "phi",
  "Cohens_w",
  "rank_epsilon_squared",
  "rank_eta_squared",
  "Kendalls_W",
  "Eta2",
  "Omega2",
  "Epsilon2",
  "Cohens_g",
  "Odds_ratio",
  "Xi",
  "AKP"
)

#' Check and resolve the effect_size argument of apa_htest()
#' @keywords internal
#' @noRd
htest_effect_size <- function(test, effect_size, paired = FALSE, call = rlang::caller_env()) {
  allowed <- switch(
    test,
    t = if (paired) {
      c("d_av", "d_z", "d_rm", "g_av", "g_z", "g_rm", "cohens_d", "hedges_g")
    } else {
      c("cohens_d", "hedges_g")
    },
    wilcoxon = "rank_biserial",
    cor = character(0),
    chisq = c("cramers_v", "phi", "cohens_w"),
    fisher = c("cramers_v", "phi", "oddsratio"),
    mcnemar = "cohens_g",
    kruskal = c("rank_epsilon_squared", "rank_eta_squared"),
    oneway = c("eta_squared", "omega_squared", "epsilon_squared"),
    friedman = "kendalls_w",
    yuen = if (paired) "xi" else c("xi", "akp"),
    t1way = "xi",
    rmanova = character(0)
  )
  if (is.null(effect_size)) {
    return(if (length(allowed) > 0) allowed[1] else "none")
  }
  if (!is.character(effect_size) || length(effect_size) != 1) {
    cli::cli_abort("{.arg effect_size} must be a single string or {.code NULL}.", call = call)
  }
  if (effect_size == "none") {
    return("none")
  }
  if (test == "rmanova") {
    cli::cli_abort(c(
      "Robust repeated-measures analyses of variance have no effect size.",
      i = "Use {.code effect_size = NULL} or {.code effect_size = \"none\"}."
    ), call = call)
  }
  if (test == "cor") {
    cli::cli_abort(c(
      "Correlation tests show the correlation as the effect size.",
      i = "Use {.code effect_size = NULL} or {.code effect_size = \"none\"}."
    ), call = call)
  }
  # The short names of apa_anova() also work for one-way analyses (ARG-2)
  if (test == "oneway" && effect_size %in% c("eta", "omega", "epsilon")) {
    effect_size <- paste0(effect_size, "_squared")
  }
  if (!(effect_size %in% allowed)) {
    cli::cli_abort(
      "For {.code test = \"{test}\"}, {.arg effect_size} must be {.or {.val {c(allowed, 'none')}}}, not {.val {effect_size}}.",
      call = call
    )
  }
  if (paired) {
    effect_size <- switch(effect_size, cohens_d = "d_av", hedges_g = "g_av", effect_size)
  }
  effect_size
}

# Outcomes, pairs, and groups ----

#' Outcomes on the left side of an apa_htest() formula
#'
#' @returns character vector of outcome names, or a list of length-2
#'   character vectors for `Pair()` terms
#' @keywords internal
#' @noRd
htest_outcomes <- function(lhs, call = rlang::caller_env()) {
  split_plus <- function(e) {
    if (is.call(e) && identical(e[[1]], as.name("+")) && length(e) == 3) {
      c(split_plus(e[[2]]), list(e[[3]]))
    } else {
      list(e)
    }
  }
  terms <- split_plus(lhs)
  is_pair <- purrr::map_lgl(terms, \(e) is.call(e) && identical(e[[1]], as.name("Pair")))
  if (any(is_pair) && !all(is_pair)) {
    cli::cli_abort(c(
      "{.arg formula} can't mix {.fn Pair} terms with single outcomes.",
      i = "Make one table of paired tests and another of the other tests."
    ), call = call)
  }
  if (all(is_pair)) {
    pair_error <- "{.fn Pair} takes two variables, as in {.code Pair(pre, post)}."
    return(lapply(terms, \(e) {
      args <- as.list(e)[-1]
      if (length(args) != 2 || !all(purrr::map_lgl(args, is.name))) {
        cli::cli_abort(pair_error, call = call)
      }
      purrr::map_chr(args, as.character)
    }))
  }
  outcomes <- all.vars(lhs)
  if (length(outcomes) == 0) {
    cli::cli_abort("{.arg formula} needs at least one outcome variable on the left.", call = call)
  }
  outcomes
}

#' Headings for the first and second variables of paired tests
#' @keywords internal
#' @noRd
htest_pair_labels <- function(pair_labels, pairs, formatter, call = rlang::caller_env()) {
  if (!is.null(pair_labels)) {
    if (!is.character(pair_labels) || length(pair_labels) != 2) {
      cli::cli_abort("{.arg pair_labels} must be a character vector of length 2.", call = call)
    }
    return(pair_labels)
  }
  if (length(pairs) == 1) {
    return(formatter(pairs[[1]]))
  }
  c("First", "Second")
}

#' Differences of a pair of variables, or the first if they are not numeric
#' @keywords internal
#' @noRd
numeric_difference <- function(data, pair) {
  a <- data[[pair[1]]]
  b <- data[[pair[2]]]
  if (is.numeric(a) && is.numeric(b)) a - b else a
}

#' The groups of a grouping variable, in factor level order
#'
#' @param several if `TRUE`, two or more groups (tests of several groups);
#'   otherwise exactly two
#' @keywords internal
#' @noRd
htest_groups <- function(g, name, several = FALSE, call = rlang::caller_env()) {
  if (is.factor(g)) {
    groups <- levels(droplevels(g[!is.na(g)]))
  } else {
    groups <- sort(unique(g[!is.na(g)]))
  }
  if (several) {
    if (length(groups) < 2) {
      cli::cli_abort(
        "The grouping variable {.var {name}} must have at least 2 groups, not {length(groups)}.",
        call = call
      )
    }
    return(groups)
  }
  if (length(groups) != 2) {
    cli::cli_abort(
      c(
        "The grouping variable {.var {name}} must have exactly 2 groups, not {length(groups)}.",
        i = "For more than two groups, use {.code test = \"oneway\"} or {.code test = \"kruskal\"}, or {.fn apa_anova}."
      ),
      call = call
    )
  }
  groups
}

#' Column formats for group descriptives, with the group as a spanner
#' (e.g., "Manual_*M*")
#' @keywords internal
#' @noRd
htest_group_formats <- function(cf, groups) {
  base <- c("M", "SD", "Mdn", "Mt")
  if (is.null(groups)) {
    return(cf)
  }
  labels <- gsub("_", " ", as.character(groups), fixed = TRUE)
  for (b in base) {
    if (is.null(cf[[b]])) {
      next # nocov
    }
    for (i in seq_along(groups)) {
      new_cf <- cf[[b]]
      new_cf@name <- paste0(b, "_", i)
      new_cf@header <- paste0(labels[i], "_", cf[[b]]@header)
      new_cf@latex <- paste0(labels[i], "_", cf[[b]]@latex)
      cf[[new_cf@name]] <- new_cf
    }
  }
  cf
}

#' Split an outcome into two groups, dropping missing values
#' @keywords internal
#' @noRd
htest_split <- function(y, x, groups) {
  ok <- !is.na(y) & !is.na(x)
  unname(lapply(groups, \(g) y[ok & x == g]))
}

#' Values and group numbers of an outcome split into groups
#' @keywords internal
#' @noRd
htest_stacked_groups <- function(ys) {
  list(
    y = unlist(ys, use.names = FALSE),
    g = factor(rep(seq_along(ys), lengths(ys)), levels = seq_along(ys))
  )
}

# Running each test ----

#' Two-sided interval of an effect size computed from the data
#'
#' effectsize takes two groups of scores, and warns that the second one could be
#' a grouping variable if it has only two different values. It never is one
#' here, so that warning is not shown. Its other warnings are.
#' @keywords internal
#' @noRd
htest_es <- function(fun, ...) {
  es <- withCallingHandlers(
    fun(..., alternative = "two.sided"),
    warning = function(w) {
      if (grepl("only\\s+2\\s+unique\\s+values", conditionMessage(w))) {
        rlang::cnd_muffle(w)
      }
    }
  )
  tibble::as_tibble(as.data.frame(es))[1, , drop = FALSE]
}

#' Rank effect size, without an interval when effectsize cannot compute one
#'
#' effectsize 1.0.3 bootstraps the intervals of rank effect sizes, which fails
#' when every resample gives the same value (e.g., Kendall's W of 1).
#' @keywords internal
#' @noRd
htest_es_rank <- function(fun, ..., ci) {
  es <- NULL
  # The bootstrap prints a message when it fails
  utils::capture.output(
    es <- tryCatch(htest_es(fun, ..., ci = ci), error = function(e) NULL)
  )
  if (is.null(es)) {
    es <- htest_es(fun, ..., ci = NULL)
    es$CI_low <- NA_real_
    es$CI_high <- NA_real_
  }
  es
}

#' Attach the test method and alternative to a row
#' @keywords internal
#' @noRd
htest_row <- function(row, test_result) {
  attr(row, "method") <- test_result$method
  attr(row, "alternative") <- if (is.null(test_result$alternative)) {
    "two.sided"
  } else {
    test_result$alternative
  }
  # For equivalence tests
  attr(row, "test") <- test_result
  row
}

#' @keywords internal
#' @noRd
htest_t <- function(y, x, groups, name, var_equal, mu, effect_size, ci, ..., call = rlang::caller_env()) {
  check_numeric_outcome(y, name, "t", call = call)
  es_fun <- switch(
    effect_size,
    cohens_d = effectsize::cohens_d,
    hedges_g = effectsize::hedges_g,
    none = NULL
  )
  if (is.null(x)) {
    y <- y[!is.na(y)]
    tt <- stats::t.test(y, mu = mu, conf.level = ci, ...)
    row <- tibble::tibble(M = mean(y), SD = stats::sd(y))
    if (!is.null(es_fun)) {
      es <- htest_es(es_fun, y, mu = mu, ci = ci)
    }
  } else {
    xy <- htest_split(y, x, groups)
    tt <- stats::t.test(
      xy[[1]],
      xy[[2]],
      var.equal = var_equal,
      mu = mu,
      conf.level = ci,
      ...
    )
    row <- tibble::tibble(
      M_1 = mean(xy[[1]]),
      SD_1 = stats::sd(xy[[1]]),
      M_2 = mean(xy[[2]]),
      SD_2 = stats::sd(xy[[2]])
    )
    if (!is.null(es_fun)) {
      es <- htest_es(es_fun, xy[[1]], xy[[2]], mu = mu, pooled_sd = var_equal, ci = ci)
    }
  }
  row$t <- unname(tt$statistic)
  row$df_error <- unname(tt$parameter)
  row$p <- tt$p.value
  if (!is.null(es_fun)) {
    row <- dplyr::bind_cols(row, es[setdiff(colnames(es), "CI")])
  }
  htest_row(row, tt)
}

#' @keywords internal
#' @noRd
htest_wilcoxon <- function(y, x, groups, name, mu, effect_size, ci, ..., call = rlang::caller_env()) {
  check_numeric_outcome(y, name, "wilcoxon", call = call)
  if (is.null(x)) {
    y <- y[!is.na(y)]
    wt <- stats::wilcox.test(y, mu = mu, ...)
    row <- tibble::tibble(Mdn = stats::median(y), V = unname(wt$statistic))
    if (effect_size != "none") {
      es <- htest_es(effectsize::rank_biserial, y, mu = mu, ci = ci)
    }
  } else {
    xy <- htest_split(y, x, groups)
    wt <- stats::wilcox.test(xy[[1]], xy[[2]], mu = mu, ...)
    row <- tibble::tibble(
      Mdn_1 = stats::median(xy[[1]]),
      Mdn_2 = stats::median(xy[[2]]),
      W = unname(wt$statistic)
    )
    if (effect_size != "none") {
      es <- htest_es(effectsize::rank_biserial, xy[[1]], xy[[2]], mu = mu, ci = ci)
    }
  }
  row$p <- wt$p.value
  if (effect_size != "none") {
    row <- dplyr::bind_cols(row, es[setdiff(colnames(es), "CI")])
  }
  htest_row(row, wt)
}

#' Complete pairs of two paired variables
#' @keywords internal
#' @noRd
htest_pairs <- function(y1, y2, vars, test, call = rlang::caller_env()) {
  check_numeric_outcome(y1, vars[1], test, call = call)
  check_numeric_outcome(y2, vars[2], test, call = call)
  ok <- !is.na(y1) & !is.na(y2)
  list(y1[ok], y2[ok])
}

#' @keywords internal
#' @noRd
htest_t_paired <- function(y1, y2, vars, mu, effect_size, ci, ..., call = rlang::caller_env()) {
  xy <- htest_pairs(y1, y2, vars, "t", call = call)
  tt <- stats::t.test(xy[[1]], xy[[2]], paired = TRUE, mu = mu, conf.level = ci, ...)
  row <- tibble::tibble(
    M_1 = mean(xy[[1]]),
    SD_1 = stats::sd(xy[[1]]),
    M_2 = mean(xy[[2]]),
    SD_2 = stats::sd(xy[[2]]),
    t = unname(tt$statistic),
    df_error = unname(tt$parameter),
    p = tt$p.value
  )
  if (effect_size != "none") {
    es <- htest_es(
      effectsize::repeated_measures_d,
      xy[[1]],
      xy[[2]],
      mu = mu,
      method = sub("^[dg]_", "", effect_size),
      adjust = startsWith(effect_size, "g_"),
      ci = ci
    )
    # effectsize names the column d_* even with the small-sample correction
    colnames(es)[1] <- effect_size
    row <- dplyr::bind_cols(row, es[setdiff(colnames(es), "CI")])
  }
  htest_row(row, tt)
}

#' @keywords internal
#' @noRd
htest_wilcoxon_paired <- function(y1, y2, vars, mu, effect_size, ci, ..., call = rlang::caller_env()) {
  xy <- htest_pairs(y1, y2, vars, "wilcoxon", call = call)
  wt <- stats::wilcox.test(xy[[1]], xy[[2]], paired = TRUE, mu = mu, ...)
  row <- tibble::tibble(
    Mdn_1 = stats::median(xy[[1]]),
    Mdn_2 = stats::median(xy[[2]]),
    V = unname(wt$statistic),
    p = wt$p.value
  )
  if (effect_size != "none") {
    es <- htest_es(
      effectsize::rank_biserial,
      xy[[1]],
      xy[[2]],
      paired = TRUE,
      mu = mu,
      ci = ci
    )
    row <- dplyr::bind_cols(row, es[setdiff(colnames(es), "CI")])
  }
  htest_row(row, wt)
}

#' @keywords internal
#' @noRd
htest_cor <- function(y, x, name, method, ci, ..., call = rlang::caller_env()) {
  check_numeric_outcome(y, name, "cor", call = call)
  ok <- !is.na(y) & !is.na(x)
  ct <- stats::cor.test(y[ok], x[ok], method = method, conf.level = ci, ...)
  est_col <- switch(method, pearson = "r", spearman = "rho", kendall = "tau")
  row <- tibble::tibble(n = sum(ok))
  row[[est_col]] <- unname(ct$estimate)
  if (!is.null(ct$conf.int)) {
    row$CI_low <- ct$conf.int[1]
    row$CI_high <- ct$conf.int[2]
  }
  if (method == "pearson") {
    row$t <- unname(ct$statistic)
    row$df_error <- unname(ct$parameter)
  }
  row$p <- ct$p.value
  htest_row(row, ct)
}

#' @keywords internal
#' @noRd
htest_chisq <- function(y, x, name, effect_size, ci, ..., call = rlang::caller_env()) {
  tab <- htest_table(y, x, name, call = call)
  ch <- stats::chisq.test(tab, ...)
  row <- tibble::tibble(
    N = sum(tab),
    Chi2 = unname(ch$statistic),
    df = unname(ch$parameter),
    p = ch$p.value
  )
  if (effect_size != "none") {
    if (effect_size == "phi" && !all(dim(tab) == 2)) {
      cli::cli_abort(
        "{.code effect_size = \"phi\"} needs 2 {cli::symbol$times} 2 tables, but {.var {name}} has a {nrow(tab)} {cli::symbol$times} {ncol(tab)} table. Use {.val cramers_v} instead.",
        call = call
      )
    }
    es <- switch(
      effect_size,
      cramers_v = htest_es(effectsize::cramers_v, tab, adjust = FALSE, ci = ci),
      phi = htest_es(effectsize::phi, tab, adjust = FALSE, ci = ci),
      cohens_w = htest_es(effectsize::cohens_w, tab, adjust = FALSE, ci = ci)
    )
    row <- dplyr::bind_cols(row, es[setdiff(colnames(es), "CI")])
  }
  htest_row(row, ch)
}

#' Table of two categorical variables, with unobserved categories dropped
#' @keywords internal
#' @noRd
htest_table <- function(y, x, name, call = rlang::caller_env()) {
  ok <- !is.na(y) & !is.na(x)
  tab <- table(y[ok], x[ok])
  tab <- tab[rowSums(tab) > 0, colSums(tab) > 0, drop = FALSE]
  if (any(dim(tab) < 2)) {
    cli::cli_abort(
      "{.var {name}} and the variable it is tested with each need at least 2 observed values.",
      call = call
    )
  }
  tab
}

#' Fisher's exact test of independence
#' @keywords internal
#' @noRd
htest_fisher <- function(y, x, name, effect_size, ci, ..., call = rlang::caller_env()) {
  tab <- htest_table(y, x, name, call = call)
  args <- list(...)
  if (is.null(args$workspace) && !all(dim(tab) == 2)) {
    args$workspace <- 2e7
  }
  ft <- do.call(stats::fisher.test, c(list(tab), args))
  row <- tibble::tibble(N = sum(tab), p = ft$p.value)
  if (effect_size != "none") {
    if (effect_size %in% c("phi", "oddsratio") && !all(dim(tab) == 2)) {
      cli::cli_abort(
        "{.code effect_size = \"{effect_size}\"} needs 2 {cli::symbol$times} 2 tables, but {.var {name}} has a {nrow(tab)} {cli::symbol$times} {ncol(tab)} table. Use {.val cramers_v} instead.",
        call = call
      )
    }
    es <- switch(
      effect_size,
      cramers_v = htest_es(effectsize::cramers_v, tab, adjust = FALSE, ci = ci),
      phi = htest_es(effectsize::phi, tab, adjust = FALSE, ci = ci),
      oddsratio = htest_es(effectsize::oddsratio, tab, ci = ci)
    )
    row <- dplyr::bind_cols(row, es[setdiff(colnames(es), "CI")])
  }
  htest_row(row, ft)
}

#' McNemar's test of two paired categorical variables
#' @keywords internal
#' @noRd
htest_mcnemar <- function(y1, y2, vars, effect_size, ci, ..., call = rlang::caller_env()) {
  ok <- !is.na(y1) & !is.na(y2)
  # Both variables get every category, so the table of pairs is square
  categories <- function(v) if (is.factor(v)) levels(droplevels(v)) else sort(unique(v))
  lv <- unique(c(categories(y1[ok]), categories(y2[ok])))
  if (length(lv) < 2) {
    cli::cli_abort(
      "{.var {vars[1]}} and {.var {vars[2]}} need at least 2 observed categories.",
      call = call
    )
  }
  tab <- table(
    factor(as.character(y1[ok]), levels = lv),
    factor(as.character(y2[ok]), levels = lv)
  )
  mt <- stats::mcnemar.test(tab, ...)
  row <- tibble::tibble(
    N = sum(tab),
    Chi2 = unname(mt$statistic),
    df = unname(mt$parameter),
    p = mt$p.value
  )
  if (effect_size != "none") {
    es <- htest_es(effectsize::cohens_g, tab, ci = ci)
    row <- dplyr::bind_cols(row, es[setdiff(colnames(es), "CI")])
  }
  htest_row(row, mt)
}

#' Kruskal-Wallis test of several groups, with a rank effect size
#' @keywords internal
#' @noRd
htest_kruskal <- function(y, x, groups, name, effect_size, ci, ..., call = rlang::caller_env()) {
  check_numeric_outcome(y, name, "kruskal", call = call)
  ys <- htest_split(y, x, groups)
  yg <- htest_stacked_groups(ys)
  kt <- stats::kruskal.test(yg$y, yg$g, ...)
  row <- tibble::as_tibble(
    stats::setNames(as.list(purrr::map_dbl(ys, stats::median)), paste0("Mdn_", seq_along(ys)))
  )
  row$Chi2 <- unname(kt$statistic)
  row$df <- unname(kt$parameter)
  row$p <- kt$p.value
  if (effect_size != "none") {
    es_fun <- switch(
      effect_size,
      rank_epsilon_squared = effectsize::rank_epsilon_squared,
      rank_eta_squared = effectsize::rank_eta_squared
    )
    es <- htest_es_rank(es_fun, yg$y, yg$g, ci = ci)
    row <- dplyr::bind_cols(row, es[setdiff(colnames(es), "CI")])
  }
  htest_row(row, kt)
}

#' stats::oneway.test() of an outcome and its groups
#'
#' It stops when formula.tools (which logistf imports) is loaded, because that
#' package changes `as.character()` of formulas. A formula without its class
#' gives the same test and is not affected.
#' @keywords internal
#' @noRd
oneway_test <- function(y, g, ...) {
  formula <- y ~ g
  attributes(formula) <- NULL
  stats::oneway.test(formula, data = data.frame(y = y, g = g), ...)
}

#' One-way analysis of variance of several groups (Welch's unless
#' var_equal), with an effect size from F
#' @keywords internal
#' @noRd
htest_oneway <- function(y, x, groups, name, var_equal, effect_size, ci, ..., call = rlang::caller_env()) {
  check_numeric_outcome(y, name, "oneway", call = call)
  ys <- htest_split(y, x, groups)
  yg <- htest_stacked_groups(ys)
  ot <- oneway_test(yg$y, yg$g, var.equal = var_equal, ...)
  descriptives <- unlist(purrr::imap(ys, \(v, i) {
    stats::setNames(c(mean(v), stats::sd(v)), paste0(c("M_", "SD_"), i))
  }))
  row <- tibble::as_tibble(as.list(descriptives))
  row$F <- unname(ot$statistic)
  row$df <- unname(ot$parameter[1])
  row$df_error <- unname(ot$parameter[2])
  row$p <- ot$p.value
  if (effect_size != "none") {
    row <- dplyr::bind_cols(row, htest_oneway_es(row$F, row$df, row$df_error, effect_size, ci))
  }
  htest_row(row, ot)
}

#' Effect size of a one-way analysis of variance from F and its degrees of
#' freedom (exact for equal variances; approximate for Welch's F)
#' @keywords internal
#' @noRd
htest_oneway_es <- function(f, df, df_error, effect_size, ci) {
  es_fun <- switch(
    effect_size,
    eta_squared = effectsize::F_to_eta2,
    omega_squared = effectsize::F_to_omega2,
    epsilon_squared = effectsize::F_to_epsilon2
  )
  es <- htest_es(es_fun, f, df, df_error, ci = ci)
  if (effect_size != "eta_squared") {
    es[c("CI_low", "CI_high")] <- f_es_ci(sub("_squared", "", effect_size), f, df, df_error, ci)
  }
  # In a one-way design, the partial effect size is the effect size
  colnames(es)[1] <- switch(
    effect_size,
    eta_squared = "Eta2",
    omega_squared = "Omega2",
    epsilon_squared = "Epsilon2"
  )
  es[setdiff(colnames(es), "CI")]
}

#' Friedman test of repeated measures in long data, with Kendall's W
#'
#' Uses the blocks observed once in every condition.
#' @param condition,block the conditions and blocks (e.g., participants)
#' @keywords internal
#' @noRd
htest_friedman <- function(y, condition, block, groups, name, block_name, effect_size, ci, ..., call = rlang::caller_env()) {
  check_numeric_outcome(y, name, "friedman", call = call)
  complete <- htest_complete_blocks(y, condition, block, groups, name, block_name, "Friedman tests", call)
  y <- complete$y
  condition <- complete$condition
  block <- complete$block
  ft <- stats::friedman.test(y, condition, block, ...)
  row <- tibble::as_tibble(stats::setNames(
    as.list(purrr::map_dbl(levels(condition), \(g) stats::median(y[condition == g]))),
    paste0("Mdn_", seq_along(groups))
  ))
  row$Chi2 <- unname(ft$statistic)
  row$df <- unname(ft$parameter)
  row$p <- ft$p.value
  if (effect_size != "none") {
    es <- htest_es_rank(effectsize::kendalls_w, y, condition, block, ci = ci)
    row <- dplyr::bind_cols(row, es[setdiff(colnames(es), "CI")])
  }
  htest_row(row, ft)
}

#' The blocks of a repeated-measures outcome observed once in every
#' condition (Friedman tests and robust repeated-measures ANOVA)
#' @param what the tests, for the error message (e.g., "Friedman tests")
#' @returns list with `y`, `condition` (factor of the groups), and `block`
#' @keywords internal
#' @noRd
htest_complete_blocks <- function(y, condition, block, groups, name, block_name, what, call) {
  ok <- !is.na(y) & !is.na(condition) & !is.na(block)
  y <- y[ok]
  condition <- as.character(condition[ok])
  block <- as.character(block[ok])
  if (anyDuplicated(data.frame(condition, block))) {
    cli::cli_abort(
      c(
        "{.var {name}} has more than one value for some combinations of {.var {block_name}} and condition.",
        i = "{what} need one row per block and condition. Average repeated values first."
      ),
      call = call
    )
  }
  complete <- names(which(table(block) == length(groups)))
  keep <- block %in% complete
  if (length(complete) < 2) {
    cli::cli_abort(
      "{.var {name}} needs at least 2 levels of {.var {block_name}} observed in every condition.",
      call = call
    )
  }
  list(
    y = y[keep],
    condition = factor(condition[keep], levels = as.character(groups)),
    block = factor(block[keep])
  )
}

# Robust tests of trimmed means (WRS2) ----

#' Row attributes of a WRS2 test, which are not htest objects
#' @keywords internal
#' @noRd
wrs2_row <- function(row, method) {
  htest_row(row, list(method = method, alternative = "two.sided"))
}

#' Yuen's test of the trimmed means of two groups, with xi or AKP's robust d
#'
#' WRS2::yuen() reports |t|, so t gets the sign of the difference (first
#' group minus second), as in t.test().
#' @keywords internal
#' @noRd
htest_yuen <- function(y, x, groups, name, trim, effect_size, ci, ..., call = rlang::caller_env()) {
  check_numeric_outcome(y, name, "yuen", call = call)
  xy <- htest_split(y, x, groups)
  d <- data.frame(y = unlist(xy), g = factor(rep(1:2, lengths(xy))))
  yt <- WRS2::yuen(y ~ g, data = d, tr = trim, ...)
  row <- tibble::tibble(
    Mt_1 = mean(xy[[1]], trim = trim),
    Mt_2 = mean(xy[[2]], trim = trim),
    t = sign(yt$diff) * abs(yt$test),
    df_error = yt$df,
    p = yt$p.value
  )
  if (effect_size == "xi") {
    es <- WRS2::yuen.effect.ci(y ~ g, data = d, tr = trim, alpha = 1 - ci)
    row$Xi <- es$effsize
    row$CI_low <- es$CI[1]
    row$CI_high <- es$CI[2]
  } else if (effect_size == "akp") {
    es <- WRS2::akp.effect(y ~ g, data = d, tr = trim, alpha = round(1 - ci, 10))
    row$AKP <- es$AKPeffect
    row$CI_low <- es$AKPci[1]
    row$CI_high <- es$AKPci[2]
  }
  wrs2_row(row, "Yuen's test")
}

#' Yuen's test of the trimmed means of two paired variables, with xi (no
#' interval: WRS2 gives none)
#' @keywords internal
#' @noRd
htest_yuen_paired <- function(y1, y2, vars, trim, effect_size, ci, ..., call = rlang::caller_env()) {
  pairs <- htest_pairs(y1, y2, vars, "yuen", call = call)
  yt <- WRS2::yuend(pairs[[1]], pairs[[2]], tr = trim, ...)
  row <- tibble::tibble(
    Mt_1 = mean(pairs[[1]], trim = trim),
    Mt_2 = mean(pairs[[2]], trim = trim),
    t = unname(yt$test),
    df_error = unname(yt$df),
    p = yt$p.value
  )
  if (effect_size == "xi") {
    row$Xi <- yt$effsize
  }
  wrs2_row(row, "Yuen's paired test")
}

#' Robust one-way analysis of variance of trimmed means, with xi
#' @keywords internal
#' @noRd
htest_t1way <- function(y, x, groups, name, trim, effect_size, ci, ..., call = rlang::caller_env()) {
  check_numeric_outcome(y, name, "t1way", call = call)
  ys <- htest_split(y, x, groups)
  yg <- htest_stacked_groups(ys)
  tw <- WRS2::t1way(y ~ g, data = data.frame(y = yg$y, g = yg$g), tr = trim, alpha = 1 - ci, ...)
  row <- tibble::as_tibble(stats::setNames(
    as.list(purrr::map_dbl(ys, \(v) mean(v, trim = trim))),
    paste0("Mt_", seq_along(ys))
  ))
  row$F <- unname(tw$test)
  row$df <- unname(tw$df1)
  row$df_error <- unname(tw$df2)
  row$p <- tw$p.value
  if (effect_size == "xi") {
    row$Xi <- tw$effsize
    row$CI_low <- tw$effsize_ci[1]
    row$CI_high <- tw$effsize_ci[2]
  }
  wrs2_row(row, "Robust one-way analysis of variance")
}

#' Robust repeated-measures analysis of variance of trimmed means
#'
#' Uses the blocks observed once in every condition, as for Friedman tests.
#' @keywords internal
#' @noRd
htest_rmanova <- function(y, condition, block, groups, name, block_name, trim, ..., call = rlang::caller_env()) {
  check_numeric_outcome(y, name, "rmanova", call = call)
  complete <- htest_complete_blocks(y, condition, block, groups, name, block_name, "Robust repeated-measures analyses of variance", call)
  rm <- WRS2::rmanova(complete$y, complete$condition, complete$block, tr = trim, ...)
  row <- tibble::as_tibble(stats::setNames(
    as.list(purrr::map_dbl(levels(complete$condition), \(g) mean(complete$y[complete$condition == g], trim = trim))),
    paste0("Mt_", seq_along(groups))
  ))
  row$F <- unname(rm$test)
  row$df <- unname(rm$df1)
  row$df_error <- unname(rm$df2)
  row$p <- rm$p.value
  wrs2_row(row, "Robust repeated-measures analysis of variance")
}

#' @keywords internal
#' @noRd
check_numeric_outcome <- function(y, name, test, call = rlang::caller_env()) {
  if (!is.numeric(y)) {
    cli::cli_abort(
      "{.code test = \"{test}\"} needs a numeric outcome, but {.var {name}} is {.obj_type_friendly {y}}.",
      call = call
    )
  }
}

# Note sentences ----

#' Record what a hypothesis test table's note needs
#' @keywords internal
#' @noRd
htest_note_record <- function(
  test,
  n_tests = 1L,
  one_sample = FALSE,
  paired = FALSE,
  var_equal = FALSE,
  mu = 0,
  trim = 0.2,
  method = "pearson",
  method_names = character(0),
  alternative = "two.sided",
  effect_size = NULL,
  effect_size_header = NULL,
  predictor = NULL,
  block = NULL,
  pair = NULL,
  abbreviations = character(0),
  starred = FALSE,
  bolded = FALSE,
  from_object = FALSE,
  kind = NULL,
  null_values = NULL,
  equivalence = NULL,
  studies = NULL,
  n = NULL
) {
  note_record(
    "htest",
    from_object = from_object,
    kind = kind,
    null_values = null_values,
    test = test,
    n_tests = n_tests,
    one_sample = one_sample,
    paired = isTRUE(paired),
    var_equal = var_equal,
    mu = mu,
    trim = trim,
    method = method,
    method_names = method_names,
    alternative = alternative,
    effect_size = effect_size,
    effect_size_header = effect_size_header,
    predictor = predictor,
    block = block,
    pair = pair,
    abbreviations = abbreviations,
    starred = isTRUE(starred),
    bolded = isTRUE(bolded),
    equivalence = equivalence,
    studies = studies,
    n = n
  )
}

#' @keywords internal
#' @noRd
htest_note_sentences <- function(record) {
  if (isTRUE(record$from_object)) {
    return(htest_object_sentences(record))
  }
  sentences <- character(0)
  mu <- sub("-", "\u2212", format(record$mu, trim = TRUE), fixed = TRUE)

  # Which tests, in the singular for one test
  one <- isTRUE(record$n_tests == 1)
  tests <- if (one) " test " else " tests "
  verb <- if (one) "compares " else "compare "
  each <- if (one) "the " else "each "
  # Paired tests compare the variables of each pair (named if just one pair)
  pair_text <- if (length(record$pair) == 2) {
    paste0(record$pair[1], " with ", record$pair[2])
  } else {
    "the two variables in each row"
  }
  test_sentence <- switch(
    record$test,
    t = if (isTRUE(record$paired)) {
      paste0("Paired *t*", tests, verb, pair_text, ".")
    } else if (record$one_sample) {
      paste0("One-sample *t*", tests, verb, each, "mean with ", mu, ".")
    } else if (isTRUE(record$var_equal)) {
      paste0(
        "Student's *t*", tests, verb, "the groups of ",
        record$predictor,
        ", assuming equal variances."
      )
    } else {
      paste0(
        "Welch's *t*", tests, verb, "the groups of ",
        record$predictor,
        " without assuming equal variances."
      )
    },
    wilcoxon = if (isTRUE(record$paired)) {
      paste0("Wilcoxon signed-rank", tests, verb, pair_text, ".")
    } else if (record$one_sample) {
      paste0("Wilcoxon signed-rank", tests, verb, each, "variable with ", mu, ".")
    } else {
      paste0("Wilcoxon rank-sum", tests, verb, "the groups of ", record$predictor, ".")
    },
    cor = paste0(
      switch(
        record$method,
        pearson = "Pearson",
        spearman = "Spearman rank",
        kendall = "Kendall rank"
      ),
      if (one) " correlation with " else " correlations with ",
      record$predictor,
      "."
    ),
    chisq = c(
      paste0(
        "Chi-square",
        tests,
        "of independence with ",
        record$predictor,
        "."
      ),
      if (any(grepl("continuity correction", record$method_names, fixed = TRUE))) {
        "2 \u00D7 2 tables use Yates's continuity correction."
      }
    ),
    fisher = paste0(
      "Fisher's exact", tests, "of independence with ", record$predictor, "."
    ),
    mcnemar = c(
      paste0("McNemar's", tests, verb, pair_text, "."),
      if (any(grepl("continuity correction", record$method_names, fixed = TRUE))) {
        "2 \u00D7 2 tables use Edwards's continuity correction."
      }
    ),
    kruskal = paste0(
      "Kruskal\u2013Wallis", tests, verb, "the groups of ", record$predictor, "."
    ),
    oneway = if (isTRUE(record$var_equal)) {
      paste0(
        if (one) "A one-way analysis of variance compares " else "One-way analyses of variance compare ",
        "the groups of ", record$predictor, ", assuming equal variances."
      )
    } else {
      paste0(
        if (one) "Welch's one-way analysis of variance compares " else "Welch's one-way analyses of variance compare ",
        "the groups of ", record$predictor, " without assuming equal variances."
      )
    },
    friedman = c(
      paste0(
        "Friedman", tests, verb, "the conditions of ", record$predictor,
        " within ", record$block, "."
      ),
      paste0(
        if (one) "The test uses " else "Each test uses ",
        "the levels of ", record$block, " observed in every condition."
      )
    ),
    yuen = paste0(
      if (isTRUE(record$paired)) "Yuen's paired *t*" else "Yuen's *t*",
      tests, verb, "the ", trim_text(record$trim), " trimmed means of ",
      if (isTRUE(record$paired)) pair_text else paste0("the groups of ", record$predictor),
      if (!isTRUE(record$paired)) " without assuming equal variances",
      " ", cite("yuenTwosampleTrimmedUnequal1974"), "."
    ),
    t1way = paste0(
      if (one) "A robust one-way analysis of variance compares " else "Robust one-way analyses of variance compare ",
      "the ", trim_text(record$trim), " trimmed means of the groups of ", record$predictor,
      " without assuming equal variances."
    ),
    rmanova = c(
      paste0(
        if (one) "A robust repeated-measures analysis of variance compares " else "Robust repeated-measures analyses of variance compare ",
        "the ", trim_text(record$trim), " trimmed means of the conditions of ", record$predictor,
        " within ", record$block, ", with adjusted degrees of freedom."
      ),
      paste0(
        if (one) "The test uses " else "Each test uses ",
        "the levels of ", record$block, " observed in every condition."
      )
    )
  )
  if (record$test %in% c("yuen", "t1way", "rmanova")) {
    test_sentence <- c(
      test_sentence,
      paste0(
        if (one) "The test is " else "The tests are ",
        "from the WRS2 package ", cite("mairRobustStatisticalMethods2020"), "."
      )
    )
  }
  sentences <- c(sentences, test_sentence, tests_n_sentence(record$n, "test"), htest_studies_sentences(record))

  # Hypothesized difference for two-group tests
  if (!record$one_sample && record$test %in% c("t", "wilcoxon") && record$mu != 0) {
    sentences <- c(
      sentences,
      paste0(
        "The hypothesized difference between ",
        if (isTRUE(record$paired)) "variables" else "groups",
        " is ",
        mu,
        "."
      )
    )
  }

  # One-sided tests
  alternative <- setdiff(record$alternative, "two.sided")
  if (length(alternative) > 0) {
    sentences <- c(
      sentences,
      paste0(
        if (one) "The *p*-value is one-sided (alternative: " else "*p*-values are one-sided (alternative: ",
        paste(gsub(".", " ", alternative, fixed = TRUE), collapse = ", "),
        ")."
      )
    )
  }

  if (!is.null(record$equivalence)) {
    sentences <- c(sentences, equivalence_sentences(record$equivalence, one))
  }

  # How the effect size was computed
  if (
    record$test == "t" &&
      !record$one_sample &&
      isTRUE(record$effect_size %in% c("Cohens_d", "Hedges_g"))
  ) {
    sentences <- c(
      sentences,
      paste0(
        record$effect_size_header,
        if (isTRUE(record$var_equal)) {
          " uses the pooled standard deviation."
        } else {
          " uses the average of the two groups' variances."
        }
      )
    )
  }

  if (record$test == "oneway" && !isTRUE(record$var_equal) && length(record$effect_size_header) > 0) {
    sentences <- c(
      sentences,
      paste0(
        record$effect_size_header,
        " is approximated from Welch's *F* and its degrees of freedom."
      )
    )
  }

  if (identical(record$effect_size, "Xi")) {
    sentences <- c(
      sentences,
      paste0(
        record$effect_size_header,
        " is the explanatory measure of effect size ",
        cite("wilcoxMeasuringEffectSize2011"),
        if (!isTRUE(record$paired)) ", with a percentile bootstrap confidence interval",
        "."
      ),
      if (record$test == "yuen" && !isTRUE(record$paired)) {
        "For groups of different sizes, it is computed from random subsamples of the larger group."
      }
    )
  }
  if (identical(record$effect_size, "AKP")) {
    sentences <- c(
      sentences,
      paste0(
        record$effect_size_header,
        " is the robust standardized difference",
        cite("alginaAlternativeCohensStandardized2005", narrative = TRUE, before = " of "),
        ": the difference in trimmed means divided by the pooled winsorized standard deviation, rescaled to estimate the standard deviation of a normal distribution, with a percentile bootstrap confidence interval."
      )
    )
  }

  if (record$test == "fisher" && identical(record$effect_size, "Odds_ratio")) {
    sentences <- c(
      sentences,
      paste0(
        record$effect_size_header,
        " is the odds of each outcome's first category in the first group of ",
        record$predictor,
        " divided by its odds in the second group."
      )
    )
  }

  if (isTRUE(record$paired) && isTRUE(record$effect_size %in% htest_paired_es)) {
    how <- switch(
      sub("^[dg]_", "", record$effect_size),
      av = " divides the mean difference by the average of the two variables' standard deviations",
      z = " divides the mean difference by the standard deviation of the differences",
      rm = " divides the mean difference by the standard deviation of the differences, corrected for the correlation between the variables"
    )
    sentences <- c(
      sentences,
      paste0(
        record$effect_size_header,
        how,
        if (startsWith(record$effect_size, "g_")) ", with a small-sample correction",
        " ",
        cite("lakensCalculatingReportingEffect2013"),
        "."
      )
    )
  }

  sentences <- c(sentences, abbreviation_sentence(record$abbreviations))
  c(sentences, probability_note_sentences(record$starred, record$bolded))
}

#' One definition of the trimmed means of all groups, in place of one per
#' group
#' @keywords internal
#' @noRd
htest_trimmed_abbreviation <- function(abbreviations, trim) {
  is_mt <- grepl("*M*~t~", names(abbreviations), fixed = TRUE)
  if (!any(is_mt)) {
    return(abbreviations)
  }
  c(stats::setNames(paste(trim_text(trim), "trimmed mean"), "*M*~t~"), abbreviations[!is_mt])
}

#' "20%" for a trim of .2
#' @keywords internal
#' @noRd
trim_text <- function(trim) {
  paste0(format(round(100 * (trim %||% 0.2), 1), trim = TRUE), "%")
}

#' Paired effect sizes from effectsize::repeated_measures_d()
#' @keywords internal
#' @noRd
htest_paired_es <- c("d_av", "d_z", "d_rm", "g_av", "g_z", "g_rm")

#' Probability notes for stars and bold values
#' @keywords internal
#' @noRd
probability_note_sentences <- function(starred = FALSE, bolded = FALSE) {
  sentences <- character(0)
  if (isTRUE(starred)) {
    sentences <- c(sentences, paste0(apa_p_star_note(), "."))
  }
  if (isTRUE(bolded)) {
    sentences <- c(
      sentences,
      paste0(
        "Bold values are statistically significant at *p*",
        intToUtf8(c(160, 8804, 160)),
        ".05."
      )
    )
  }
  mark_note_kind("probability", sentences)
}
