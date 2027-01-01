# Format hypothesis tests in APA style

Runs *t* tests, Wilcoxon tests, correlation tests, chi-square tests of
independence, Fisher's exact tests, McNemar's tests, one-way analyses of
variance, Kruskal–Wallis tests, Friedman tests, or robust tests of
trimmed means (Yuen's *t* tests and robust analyses of variance, from
the WRS2 package) on the variables in a data frame and makes a table
with one row per outcome variable: descriptive statistics, the test
statistic, its degrees of freedom, the *p*-value, and an effect size
with its confidence interval. Tests come from the stats package (e.g.,
[`stats::t.test()`](https://rdrr.io/r/stats/t.test.html)), and effect
sizes are computed from the data with the effectsize package (e.g.,
[`effectsize::cohens_d()`](https://easystats.github.io/effectsize/reference/cohens_d.html)).

## Usage

``` r
apa_htest(
  data,
  formula,
  test = c("t", "wilcoxon", "cor", "chisq", "fisher", "mcnemar", "kruskal", "oneway",
    "friedman", "yuen", "t1way", "rmanova"),
  effect_size = NULL,
  ci = getOption("apa7.ci", 0.95),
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
)
```

## Arguments

- data:

  data frame, a named list of data frames for the same tests in several
  studies (see **Several studies**), or test results already computed:
  an `htest` object from
  [`stats::t.test()`](https://rdrr.io/r/stats/t.test.html),
  [`stats::wilcox.test()`](https://rdrr.io/r/stats/wilcox.test.html),
  [`stats::cor.test()`](https://rdrr.io/r/stats/cor.test.html),
  [`stats::chisq.test()`](https://rdrr.io/r/stats/chisq.test.html),
  [`stats::fisher.test()`](https://rdrr.io/r/stats/fisher.test.html),
  [`stats::mcnemar.test()`](https://rdrr.io/r/stats/mcnemar.test.html),
  [`stats::oneway.test()`](https://rdrr.io/r/stats/oneway.test.html),
  [`stats::kruskal.test()`](https://rdrr.io/r/stats/kruskal.test.html),
  or
  [`stats::friedman.test()`](https://rdrr.io/r/stats/friedman.test.html),
  or a list of such objects (named lists label the rows). Objects of
  different kinds give one table of different tests (see **Different
  tests in one table**). See **Test results**. Also Bayes factor tests
  from the BayesFactor package, or a list of them (see **Bayes
  factors**).

- formula:

  two-sided formula with outcome variables on the left and a grouping or
  predictor variable on the right. Several outcomes are joined with `+`
  (e.g., `mpg + hp ~ am`), and each gets its own row. For one-sample *t*
  tests and Wilcoxon signed-rank tests, use `1` on the right (e.g.,
  `mpg ~ 1`). For paired tests, put each pair of variables in
  [`Pair()`](https://rdrr.io/r/stats/Pair.html) with `1` on the right
  (e.g., `Pair(pre, post) ~ 1`, or
  `Pair(anx1, anx2) + Pair(dep1, dep2) ~ 1` for several pairs), as for
  McNemar's tests of paired categorical variables. For Friedman tests,
  put the conditions and the blocks (e.g., participants) on the right,
  separated by `|`, as in
  [`stats::friedman.test()`](https://rdrr.io/r/stats/friedman.test.html)
  (e.g., `score ~ condition | id`, with one row per participant and
  condition).

  Variables can be computed in the formula, as in `log(mpg) ~ am` or
  `mpg ~ cut(wt, 2)`. Put sums and other arithmetic with a constant in
  [`I()`](https://rdrr.io/r/base/AsIs.html) (e.g., `I(mpg + 1) ~ am`).

  A list of formulas, named by test (e.g.,
  `list(t = mpg + wt ~ am, chisq = vs ~ am, cor = mpg ~ hp)`), gives one
  table of different tests (see **Different tests in one table**).
  Unnamed formulas use `test`.

- test:

  type of test (default `"t"`):

  - `"t"`: *t* test comparing the means of two groups (Welch's test
    unless `var_equal = TRUE`), a paired *t* test, or a one-sample *t*
    test comparing a mean with `mu`

  - `"wilcoxon"`: Wilcoxon rank-sum test comparing two groups, or a
    Wilcoxon signed-rank test of paired variables or of a variable
    compared with `mu`

  - `"cor"`: correlation test of each outcome with the variable on the
    right

  - `"chisq"`: chi-square test of independence of each outcome with the
    variable on the right

  - `"fisher"`: Fisher's exact test of independence of each outcome with
    the variable on the right
    ([`stats::fisher.test()`](https://rdrr.io/r/stats/fisher.test.html))

  - `"mcnemar"`: McNemar's test of the marginal homogeneity of two
    paired categorical variables, such as a yes-or-no answer before and
    after an intervention
    ([`stats::mcnemar.test()`](https://rdrr.io/r/stats/mcnemar.test.html);
    `Pair(before, after) ~ 1`)

  - `"oneway"`: one-way analysis of variance comparing the means of two
    or more groups
    ([`stats::oneway.test()`](https://rdrr.io/r/stats/oneway.test.html);
    Welch's test unless `var_equal = TRUE`)

  - `"kruskal"`: Kruskal–Wallis test comparing two or more groups
    ([`stats::kruskal.test()`](https://rdrr.io/r/stats/kruskal.test.html))

  - `"friedman"`: Friedman test comparing two or more conditions
    measured in the same blocks
    ([`stats::friedman.test()`](https://rdrr.io/r/stats/friedman.test.html))

  - `"yuen"`: Yuen's *t* test comparing the trimmed means of two groups
    without assuming equal variances
    ([`WRS2::yuen()`](https://rdrr.io/pkg/WRS2/man/yuen.html)), or of
    two paired variables ([`Pair()`](https://rdrr.io/r/stats/Pair.html),
    [`WRS2::yuend()`](https://rdrr.io/pkg/WRS2/man/yuend.html))

  - `"t1way"`: robust one-way analysis of variance comparing the trimmed
    means of two or more groups without assuming equal variances
    ([`WRS2::t1way()`](https://rdrr.io/pkg/WRS2/man/t1way.html))

  - `"rmanova"`: robust repeated-measures analysis of variance comparing
    the trimmed means of two or more conditions within blocks, written
    as for Friedman tests (`score ~ condition | id`;
    [`WRS2::rmanova()`](https://rdrr.io/pkg/WRS2/man/rmanova.html))

- effect_size:

  effect size to display. If `NULL` (default), the effect size is
  Cohen's *d* (`"cohens_d"`) for *t* tests, the rank-biserial
  correlation (`"rank_biserial"`) for Wilcoxon tests, Cramér's *V*
  (`"cramers_v"`) for chi-square and Fisher's exact tests, Cohen's *g*
  (`"cohens_g"`) for McNemar's tests, \\\eta^2\\ (`"eta_squared"`) for
  one-way analyses of variance, rank \\\epsilon^2\\
  (`"rank_epsilon_squared"`) for Kruskal–Wallis tests, and Kendall's *W*
  (`"kendalls_w"`) for Friedman tests. *t* tests can also show Hedges'
  *g* (`"hedges_g"`), chi-square tests can show \\\phi\\ (`"phi"`, for 2
  \\\times\\ 2 tables) or Cohen's *w* (`"cohens_w"`), Fisher's exact
  tests can show \\\phi\\ or the odds ratio (`"oddsratio"`, for 2
  \\\times\\ 2 tables, from
  [`effectsize::oddsratio()`](https://easystats.github.io/effectsize/reference/oddsratio.html)),
  one-way analyses of variance can show \\\omega^2\\ (`"omega_squared"`)
  or \\\epsilon^2\\ (`"epsilon_squared"`) (the short names of
  [`apa_anova()`](https://wjschne.github.io/apa7/reference/apa_anova.md),
  `"eta"`, `"omega"`, and `"epsilon"`, also work), and Kruskal–Wallis
  tests can show rank \\\eta^2\\ (`"rank_eta_squared"`). Yuen's tests
  and robust one-way analyses of variance show the explanatory measure
  of effect size \\\xi\\ (`"xi"`; Wilcox & Tian, 2011), and Yuen's tests
  of two independent groups can show the robust standardized difference
  *d*~R~ of Algina et al. (2005) (`"akp"`); robust repeated-measures
  analyses of variance have none. Use `"none"` for no effect size.
  Correlation tests show the correlation itself.

  For paired *t* tests, Cohen's *d* is *d*~av~ (`"d_av"`), which divides
  the mean difference by the average of the two variables' standard
  deviations, so it is comparable to *d* for two independent groups.
  Other choices are *d*~z~ (`"d_z"`, divided by the standard deviation
  of the differences) and *d*~rm~ (`"d_rm"`, *d*~z~ corrected for the
  correlation between the variables), and Hedges' *g* versions with a
  small-sample correction (`"g_av"`, `"g_z"`, `"g_rm"`; `"hedges_g"` is
  `"g_av"`). These come from
  [`effectsize::repeated_measures_d()`](https://easystats.github.io/effectsize/reference/repeated_measures_d.html).

- ci:

  confidence level of the effect size interval (for correlation tests,
  the interval of Pearson's *r*), default .95, or .90 with `equivalence`
  (see **Equivalence tests**). Intervals are two-sided.

- var_equal:

  if `TRUE`, two-group *t* tests assume equal variances (Student's *t*
  test), and Cohen's *d* uses the pooled standard deviation. If `FALSE`
  (default), Welch's *t* test is used, and Cohen's *d* uses the average
  of the two groups' variances. For one-way analyses of variance, `TRUE`
  gives the classic *F* test and `FALSE` (default) Welch's *F* test.

- mu:

  value that one-sample tests compare each variable with (for two-group
  tests, the hypothesized difference in location)

- trim:

  proportion of each end of the data trimmed for the robust tests
  (`"yuen"`, `"t1way"`, and `"rmanova"`) and their trimmed means,
  default .2 (20% trimmed means). It must be from 0 to less than .5.

- method:

  correlation coefficient: `"pearson"` (default), `"spearman"`, or
  `"kendall"`

- descriptives:

  if `TRUE` (default), the table shows each group's mean and standard
  deviation (*t* tests and one-way analyses of variance) or median
  (Wilcoxon, Kruskal–Wallis, and Friedman tests), trimmed mean (Yuen's
  tests and robust analyses of variance), or each variable's sample size
  (correlation, chi-square, and Fisher's exact tests) or number of pairs
  (McNemar's tests).

- pair_labels:

  for paired tests, labels of the first and second variable of each
  pair, used as the headings above their descriptive statistics (e.g.,
  `c("Pretest", "Posttest")`). If `NULL` (default), the headings are the
  variable names when there is one pair, and "First" and "Second"
  otherwise.

- format_variable_names:

  if `TRUE` (default), code-like variable names are formatted with the
  `Parameter` column format (e.g., `life_satisfaction` becomes "Life
  satisfaction"). Set to `FALSE` to show names without labels exactly as
  they are.

- labels:

  named character vector of variable labels, named by the variables
  (e.g., `c(bdi = "Depression")`), used as written in the rows,
  headings, and note. They are added to the default labels set with
  [`apa7_defaults()`](https://wjschne.github.io/apa7/reference/apa7_defaults.md)
  (`labels`, or the `labels` of `column_formats`), and replace them for
  the variables they name. Not used for `htest` objects.

- starred:

  columns to star with significant *p*-values (e.g., `"t"`). Default
  `NA` (none).

- bolded:

  columns to bold, if significant. Default `NA` (none).

- column_formats:

  column_formats object to format columns. If NULL, the default
  column_formats is used.

- equivalence:

  equivalence bounds of *t* tests and Pearson correlations: the smallest
  differences (or correlations) that would matter. A single number *x*
  means \\-x\\ and \\x\\, and two numbers are the lower and upper bounds
  (e.g., `c(-1, 3)`). For different bounds for each outcome, use a list
  named by the outcomes (e.g., `list(anxiety = 2, stress = c(-1, 3))`;
  pairs are named like `"pre vs. post"`). `NULL` (default) means no
  equivalence tests. See **Equivalence tests**.

- equivalence_units:

  units of the bounds of *t* tests: `"raw"` (default) for the units of
  the outcome, or `"sd"` for standard deviations (i.e., bounds of
  Cohen's *d*)

- ...:

  further arguments passed to the test function (e.g.,
  `alternative = "greater"`, or `correct = FALSE` for
  [`stats::chisq.test()`](https://rdrr.io/r/stats/chisq.test.html) and
  [`stats::mcnemar.test()`](https://rdrr.io/r/stats/mcnemar.test.html))

## Value

`apa7_tbl` (tibble)

## Details

Each test uses the rows in which both the outcome and the grouping (or
predictor) variable are observed. For two-group tests, the grouping
variable must have exactly two observed values, and differences are the
first group (in factor level order) minus the second. Paired tests use
the rows in which both variables of the pair are observed, and
differences are the first variable minus the second.

Effect sizes are computed from the data rather than from the test
statistic, so Cohen's *d* for Welch's test is exact rather than
approximated from *t*. The exception is one-way analyses of variance,
whose effect sizes come from *F* and its degrees of freedom (e.g.,
[`effectsize::F_to_eta2()`](https://easystats.github.io/effectsize/reference/F_to_eta2.html)):
exact for the classic *F* test, and an approximation for Welch's *F*
test, which the note says.

Kruskal–Wallis and one-way analyses of variance use the rows in which
the outcome and the grouping variable are observed, and each group's
descriptive statistics get a column. Friedman tests use the blocks
observed once in every condition (other blocks are dropped), and give an
error if a block has more than one value in a condition. With the
version of effectsize on CRAN at this writing (1.0.3), the confidence
intervals of rank \\\epsilon^2\\, rank \\\eta^2\\, and Kendall's *W* are
bootstrapped, so set a seed (e.g., `set.seed(1)`) for reproducible
intervals.

Robust tests of trimmed means come from the WRS2 package (Mair & Wilcox,
2020). Yuen's *t* has the sign of the difference between the trimmed
means (the first group minus the second), as for
[`stats::t.test()`](https://rdrr.io/r/stats/t.test.html); WRS2 prints
its absolute value. The confidence intervals of \\\xi\\ and *d*~R~ are
percentile bootstrap intervals, and \\\xi\\ for groups of different
sizes is computed from random subsamples of the larger group, so set a
seed (e.g., `set.seed(1)`) for reproducible values. WRS2 gives no
interval for \\\xi\\ of paired variables. Robust repeated-measures
analyses of variance use the blocks observed once in every condition, as
Friedman tests do, and their degrees of freedom are adjusted for
departures from sphericity. These tests are two-sided.

Fisher's exact tests have no test statistic, so the table shows the
*p*-value and the effect size. Tables larger than 2 \\\times\\ 2 get a
larger workspace (`workspace = 2e7`, as in
[`apa_chisq()`](https://wjschne.github.io/apa7/reference/apa_chisq.md))
unless `...` sets it. The odds ratio is the odds of the outcome's first
category (in factor level order) in the first group divided by its odds
in the second group, with a Wald interval from
[`effectsize::oddsratio()`](https://easystats.github.io/effectsize/reference/oddsratio.html);
it is the sample odds ratio, not the conditional estimate that
[`stats::fisher.test()`](https://rdrr.io/r/stats/fisher.test.html)
prints. McNemar's tests use the pairs in which both variables are
observed, and the two variables' categories are combined, so the table
of pairs is square. 2 \\\times\\ 2 tables use Edwards's continuity
correction unless `correct = FALSE`. Cohen's *g* is from
[`effectsize::cohens_g()`](https://easystats.github.io/effectsize/reference/cohens_g.html).

Use [`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
to write a table note that says which tests were done, how the effect
size was computed, and what the abbreviations stand for.

## Different tests in one table

A list of formulas named by test, or a list of `htest` objects of
different kinds, gives one table with a row for each test, in the order
given. Since the kinds of tests report different statistics, the table
has the same columns for every test: the variable, the test (which names
its statistic, e.g., "Welch's *t*" or "\\\chi^2\\"), the statistic, its
degrees of freedom, the *p*-value, the effect size (named in each row),
its value, and its confidence interval. Correlations show the
correlation with its degrees of freedom rather than their *t* statistic,
*F* tests show both of their degrees of freedom (e.g., "2, 37.74"), and
Wilcoxon and Fisher's exact tests have no degrees of freedom (and
Fisher's exact tests no statistic). Descriptive statistics differ by
kind, so they are left out; use
[`apa_descriptives()`](https://wjschne.github.io/apa7/reference/apa_descriptives.md),
or a table of one kind of test, for them.

The numbers are those of the tables of one kind of test. `effect_size`
applies to the tests it concerns (e.g., `"hedges_g"` to *t* tests), and
the others show their default effect size. Other arguments (e.g., `ci`,
`labels`, and those passed to the tests in `...`) apply to every test.
Stars and bold (`starred` and `bolded`) can be added to `"p"`,
`"Statistic"`, or `"Value"`.
[`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
combines the sentences of each kind of test.

## Test results

`htest` objects keep the test statistic, its degrees of freedom, and the
*p*-value, but not the data, so `formula` and the arguments that control
the tests are not used, and effect sizes are computed from what the
objects keep:

- One-sample and paired *t* tests: Cohen's *d* (*d*~z~ for paired tests)
  is exactly \\t/\sqrt{n}\\, with an exact interval from the noncentral
  *t* distribution.

- Two-sample *t* tests: Cohen's *d* is approximated as \\2t/\sqrt{df}\\
  ([`effectsize::t_to_d()`](https://easystats.github.io/effectsize/reference/t_to_r.html)),
  which assumes groups of equal size, and the note says so. For exact
  values, give `apa_htest()` the data instead.

- Correlation tests: the correlation and, for Pearson's *r*, its
  interval and the sample size.

- Chi-square tests of independence: Cramér's *V*, \\\phi\\, or Cohen's
  *w*, computed from the observed table that the object keeps.

- One-way analyses of variance
  ([`stats::oneway.test()`](https://rdrr.io/r/stats/oneway.test.html)):
  \\\eta^2\\, \\\omega^2\\, or \\\epsilon^2\\ from *F* and its degrees
  of freedom, as for data.

- Wilcoxon, Kruskal–Wallis, Friedman, Fisher's exact, McNemar's, and
  chi-square goodness-of-fit tests: no effect size, because the objects
  do not keep the sample sizes.

The rows are labeled by the list's names or, if unnamed, by the objects'
data names (e.g., "mpg by am"). The table has no descriptive statistics.

## Several studies

A named list of data frames (e.g.,
`list("Study 1" = d1, "Study 2" = d2)`, or `split(d, d$study)`) runs the
tests of `formula` in each of them. With several outcomes, each study is
a heading over its tests. With one outcome, each study has a row. The
note gives the sample size of each study: the cases in the tests, or
their range if the tests of a study have different cases. An outcome
that a study does not have is left out of that study, with a message.
The two groups of a test must be the same in every study, and are in the
order that they have in the first. For odds ratios, so are the
categories of the outcomes. For
[`apa_text()`](https://wjschne.github.io/apa7/reference/apa_text.md),
name the study and the outcome (e.g., `c("Study 1", "trust")`), or only
the study if there is one outcome.

## Bayes factors

Results of
[`BayesFactor::ttestBF()`](https://rdrr.io/pkg/BayesFactor/man/ttestBF.html)
(independent groups, one sample, or paired),
[`BayesFactor::correlationBF()`](https://rdrr.io/pkg/BayesFactor/man/correlationBF.html),
[`BayesFactor::proportionBF()`](https://rdrr.io/pkg/BayesFactor/man/proportionBF.html),
and
[`BayesFactor::contingencyTableBF()`](https://rdrr.io/pkg/BayesFactor/man/contingencyTableBF.html),
or a list of results of one of these kinds, give a table with a row for
each test: the posterior median of the effect (the standardized effect
size \\\delta\\, the correlation \\\rho\\, or the proportion), its
equal-tailed credible interval (`ci`), and the Bayes factor of the
alternative over the null hypothesis (BF~10~). Contingency tables show
only the Bayes factor. The posterior is summarized from 100,000 draws,
which are the same each time, so there is no need to set a seed.
[`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
names the prior and its scale, and the sampling plan of contingency
tables, and says when the alternative is an interval (`nullInterval`),
such as a one-sided alternative. The interval's Bayes factor is shown,
or that of its complement if you give only the second result (e.g.,
`bf[2]`). Rows are labeled by the list's names (or `labels`), by the
object's name, or "Test 1", "Test 2", and so on. Arguments that choose
or change a test (e.g., `mu`) are ignored, with a warning, because the
tests are already computed. Results that compare several models (e.g.,
[`BayesFactor::anovaBF()`](https://rdrr.io/pkg/BayesFactor/man/anovaBF.html)
and
[`BayesFactor::regressionBF()`](https://rdrr.io/pkg/BayesFactor/man/regressionBF.html))
give an error; for Bayesian regression and ANOVA tables, fit the model
with rstanarm or brms and use
[`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md).

## Equivalence tests

A nonsignificant *t* test does not show that two means are about the
same. With `equivalence`, the table adds a test of whether the
difference is smaller than you consider important: two one-sided *t*
tests (Schuirmann, 1987; Lakens, 2017), of whether the difference is
above the lower bound and below the upper bound. The column *p*~equiv~
has the larger of their two *p*-values, so a small value supports
equivalence. The usual test stays in the table. There are no default
bounds, because what is too small to matter depends on the outcome.
Choose the bounds before seeing the data.

The mean difference and its interval take the place of Cohen's *d* and
its interval. By default, the interval is a 90% interval, which is
inside the bounds exactly when *p*~equiv~ is less than .05. Cohen's *d*
(without an interval) is added if you give `effect_size`.

With `equivalence_units = "sd"`, the bounds are multiplied by the
standard deviation that Cohen's *d* uses (for paired tests, that of
`effect_size`: `"d_av"`, the default, `"d_z"`, or `"d_rm"`), and the
table shows Cohen's *d* with the interval of the mean difference divided
by that standard deviation. These tests are approximate, because the
standard deviation is estimated from the data.

One-sample tests compare the difference between the mean and `mu` with
the bounds. Pearson correlations are compared with bounds that are
correlations, with Fisher's *z*. `htest` objects from
[`stats::t.test()`](https://rdrr.io/r/stats/t.test.html) and
[`stats::cor.test()`](https://rdrr.io/r/stats/cor.test.html) work with
`"raw"` bounds. Other tests, one-sided tests, and tables of different
kinds of tests have no equivalence tests.

## References

Algina, J., Keselman, H. J., & Penfield, R. D. (2005). An alternative to
Cohen's standardized mean difference effect size: A robust parameter and
confidence interval in the two independent groups case. *Psychological
Methods, 10*(3), 317–328.
[doi:10.1037/1082-989X.10.3.317](https://doi.org/10.1037/1082-989X.10.3.317)

Lakens, D. (2013). Calculating and reporting effect sizes to facilitate
cumulative science: A practical primer for *t*-tests and ANOVAs.
*Frontiers in Psychology, 4*, Article 863.
[doi:10.3389/fpsyg.2013.00863](https://doi.org/10.3389/fpsyg.2013.00863)

Lakens, D. (2017). Equivalence tests: A practical primer for *t* tests,
correlations, and meta-analyses. *Social Psychological and Personality
Science, 8*(4), 355–362.
[doi:10.1177/1948550617697177](https://doi.org/10.1177/1948550617697177)

Ly, A., Verhagen, J., & Wagenmakers, E.-J. (2016). Harold Jeffreys's
default Bayes factor hypothesis tests: Explanation, extension, and
application in psychology. *Journal of Mathematical Psychology, 72*,
19–32.
[doi:10.1016/j.jmp.2015.06.004](https://doi.org/10.1016/j.jmp.2015.06.004)

Mair, P., & Wilcox, R. (2020). Robust statistical methods in R using the
WRS2 package. *Behavior Research Methods, 52*(2), 464–488.
[doi:10.3758/s13428-019-01246-w](https://doi.org/10.3758/s13428-019-01246-w)

Morey, R. D., & Rouder, J. N. (2026). *BayesFactor: Computation of Bayes
factors for common designs* (Version 0.9.12-4.8) \[Computer software\].
<https://richarddmorey.github.io/BayesFactor/>

Rouder, J. N., Speckman, P. L., Sun, D., Morey, R. D., & Iverson, G.
(2009). Bayesian *t* tests for accepting and rejecting the null
hypothesis. *Psychonomic Bulletin & Review, 16*(2), 225–237.
[doi:10.3758/PBR.16.2.225](https://doi.org/10.3758/PBR.16.2.225)

Schuirmann, D. J. (1987). A comparison of the two one-sided tests
procedure and the power approach for assessing the equivalence of
average bioavailability. *Journal of Pharmacokinetics and
Biopharmaceutics, 15*(6), 657–680.
[doi:10.1007/BF01068419](https://doi.org/10.1007/BF01068419)

Wilcox, R. R., & Tian, T. S. (2011). Measuring effect size: A robust
heteroscedastic approach for two or more groups. *Journal of Applied
Statistics, 38*(7), 1359–1368.
[doi:10.1080/02664763.2010.498507](https://doi.org/10.1080/02664763.2010.498507)

Yuen, K. K. (1974). The two-sample trimmed *t* for unequal population
variances. *Biometrika, 61*(1), 165–170.
[doi:10.1093/biomet/61.1.165](https://doi.org/10.1093/biomet/61.1.165)

## Examples

``` r
# Welch's t tests with Cohen's d
d <- mtcars
d$am <- factor(d$am, labels = c("Automatic", "Manual"))
apa_htest(d, mpg + hp + qsec ~ am)
#> # A tibble: 3 × 10
#>   Variable `Automatic_*M*` `Automatic_*SD*` `Manual_*M*` `Manual_*SD*` `*t*`
#>   <chr>    <chr>           <chr>            <chr>        <chr>         <chr>
#> 1 Mpg       17.15           3.83             24.39        6.17         −3.77
#> 2 Hp       160.26          53.91            126.85       84.06          1.27
#> 3 Qsec      18.18           1.75             17.36        1.79          1.29
#> # ℹ 4 more variables: `*df*` <chr>, `*p*` <chr>, `Cohen's *d*` <chr>,
#> #   `95% CI` <chr>

# Student's t test with Hedges' g
apa_htest(d, mpg ~ am, var_equal = TRUE, effect_size = "hedges_g")
#> # A tibble: 1 × 9
#>   Variable `Automatic_*M*` `Automatic_*SD*` `Manual_*M*` `Manual_*SD*` `*t*(30)`
#>   <chr>    <chr>           <chr>            <chr>        <chr>         <chr>    
#> 1 Mpg      17.15           3.83             24.39        6.17          −4.11    
#> # ℹ 3 more variables: `*p*` <chr>, `Hedges' *g*` <chr>, `95% CI` <chr>

# One-sample t test
apa_htest(d, mpg ~ 1, mu = 20)
#> # A tibble: 1 × 7
#>   Variable `*M*` `*SD*` `*t*(31)` `*p*` `Cohen's *d*` `95% CI`     
#>   <chr>    <chr> <chr>  <chr>     <chr> <chr>         <chr>        
#> 1 Mpg      20.09 6.03   0.09      .93   0.02          [−0.33, 0.36]

# Paired t test with d_av
d_sleep <- data.frame(drug1 = sleep$extra[1:10], drug2 = sleep$extra[11:20])
apa_htest(d_sleep, Pair(drug1, drug2) ~ 1)
#> # A tibble: 1 × 9
#>   Variable      `Drug1_*M*` `Drug1_*SD*` `Drug2_*M*` `Drug2_*SD*` `*t*(9)` `*p*`
#>   <chr>         <chr>       <chr>        <chr>       <chr>        <chr>    <chr>
#> 1 Drug1 vs. Dr… 0.75        1.79         2.33        2.00         −4.06    .003 
#> # ℹ 2 more variables: `*d*~av~` <chr>, `95% CI` <chr>

# Equivalence test: Do the means differ by less than 3 seconds?
apa_htest(d, qsec ~ am, equivalence = 3)
#> # A tibble: 1 × 10
#>   Variable `Automatic_*M*` `Automatic_*SD*` `Manual_*M*` `Manual_*SD*`
#>   <chr>    <chr>           <chr>            <chr>        <chr>        
#> 1 Qsec     18.18           1.75             17.36        1.79         
#> # ℹ 5 more variables: `*t*(25.53)` <chr>, `*p*` <chr>, `*M*~diff~` <chr>,
#> #   `90% CI` <chr>, `*p*~equiv~` <chr>

# Wilcoxon rank-sum tests with rank-biserial correlations
apa_htest(d, mpg + hp ~ am, test = "wilcoxon", exact = FALSE)
#> # A tibble: 2 × 7
#>   Variable `Automatic_*Mdn*` `Manual_*Mdn*` `*W*` `*p*` `*r*~rb~` `95% CI`    
#>   <chr>    <chr>             <chr>          <chr> <chr> <chr>     <chr>       
#> 1 Mpg       17.30             22.80          42   .002  −.66      [−.84, −.36]
#> 2 Hp       175.00            109.00         176   .05    .43      [ .04,  .70]

# Correlation tests
apa_htest(d, mpg + hp + qsec ~ wt, test = "cor")
#> # A tibble: 3 × 6
#>   Variable `*n*` `*r*` `95% CI`     `*t*(30)` `*p*`
#>   <chr>    <chr> <chr> <chr>        <chr>     <chr>
#> 1 Mpg      32    −.87  [−.93, −.74] −9.56     <.001
#> 2 Hp       32     .66  [ .40,  .82]  4.80     <.001
#> 3 Qsec     32    −.17  [−.49,  .19] −0.97      .34 

# Welch's one-way analyses of variance and Kruskal-Wallis tests
d_tooth <- ToothGrowth
d_tooth$dose <- factor(d_tooth$dose, labels = c("Low", "Medium", "High"))
apa_htest(d_tooth, len ~ dose, test = "oneway")
#> # A tibble: 1 × 13
#>   Variable `Low_*M*` `Low_*SD*` `Medium_*M*` `Medium_*SD*` `High_*M*`
#>   <chr>    <chr>     <chr>      <chr>        <chr>         <chr>     
#> 1 Len      10.60     4.50       19.74        4.42          26.10     
#> # ℹ 7 more variables: `High_*SD*` <chr>, `*F*` <chr>, `*df*~1~` <chr>,
#> #   `*df*~2~` <chr>, `*p*` <chr>, `*&eta;*^2^` <chr>, `95% CI` <chr>
set.seed(1)
apa_htest(d_tooth, len ~ dose, test = "kruskal")
#> # A tibble: 1 × 9
#>   Variable `Low_*Mdn*` `Medium_*Mdn*` `High_*Mdn*` `*&chi;*^2^` `*df*` `*p*`
#>   <chr>    <chr>       <chr>          <chr>        <chr>        <chr>  <chr>
#> 1 Len      9.85        19.25          25.95        40.67        2      <.001
#> # ℹ 2 more variables: `*&epsilon;*^2^~R~` <chr>, `95% CI` <chr>

# Friedman test of repeated measures (one row per participant and
# condition)
d_rm <- data.frame(
  id = rep(1:8, times = 3),
  condition = factor(
    rep(c("Quiet", "Music", "Noise"), each = 8),
    levels = c("Quiet", "Music", "Noise")
  ),
  recall = c(12, 15, 11, 14, 13, 16, 12, 14, 11, 16, 10, 12, 14, 13, 11,
    13, 9, 13, 8, 10, 10, 15, 9, 11)
)
apa_htest(d_rm, recall ~ condition | id, test = "friedman")
#> # A tibble: 1 × 9
#>   Variable `Quiet_*Mdn*` `Music_*Mdn*` `Noise_*Mdn*` `*&chi;*^2^` `*df*` `*p*`
#>   <chr>    <chr>         <chr>         <chr>         <chr>        <chr>  <chr>
#> 1 Recall   13.50         12.50         10            10.75        2      .005 
#> # ℹ 2 more variables: `Kendall's *W*` <chr>, `95% CI` <chr>

# Robust tests of 20% trimmed means (WRS2)
# \donttest{
if (requireNamespace("WRS2", quietly = TRUE)) {
  set.seed(1)
  apa_htest(d, mpg + hp ~ am, test = "yuen")
  apa_htest(d_tooth, len ~ dose, test = "t1way")
  apa_htest(d_rm, recall ~ condition | id, test = "rmanova")
}
#> # A tibble: 1 × 8
#>   Variable `Quiet_*M*~t~` `Music_*M*~t~` `Noise_*M*~t~` `*F*` `*df*~1~`
#>   <chr>    <chr>          <chr>          <chr>          <chr> <chr>    
#> 1 Recall   13.33          12.33          10.33          23.66 1.80     
#> # ℹ 2 more variables: `*df*~2~` <chr>, `*p*` <chr>
# }

# Chi-square tests of independence with Cramer's V
d$cyl <- factor(d$cyl)
d$vs <- factor(d$vs, labels = c("V-shaped", "Straight"))
tbl <- apa_htest(d, cyl + vs ~ am, test = "chisq")
#> Warning: Chi-squared approximation may be incorrect
tbl
#> # A tibble: 2 × 7
#>   Variable `*N*` `*&chi;*^2^` `*df*` `*p*` `Cramér's *V*` `95% CI`  
#>   <chr>    <chr> <chr>        <chr>  <chr> <chr>          <chr>     
#> 1 Cyl      32    8.74         2      .01   .52            [.11, .85]
#> 2 Vs       32    0.35         1      .56   .17            [.00, .51]
apa_note(tbl)
#> [1] "Chi-square tests of independence with Am. 2 × 2 tables use Yates's continuity correction. *N* = 32. CI = confidence interval for Cramér's *V*."

# Fisher's exact tests with odds ratios
apa_htest(d, vs ~ am, test = "fisher", effect_size = "oddsratio")
#> # A tibble: 1 × 5
#>   Variable `*N*` `*p*` `*OR*` `95% CI`    
#>   <chr>    <chr> <chr> <chr>  <chr>       
#> 1 Vs       32    .47   2.00   [0.48, 8.40]

# McNemar's test of paired yes-or-no answers
d_vote <- data.frame(
  before = factor(rep(c("Yes", "No", "Yes", "No"), times = c(30, 12, 4, 26))),
  after = factor(rep(c("Yes", "Yes", "No", "No"), times = c(30, 12, 4, 26)))
)
apa_htest(d_vote, Pair(before, after) ~ 1, test = "mcnemar")
#> # A tibble: 1 × 7
#>   Variable         `*N*` `*&chi;*^2^` `*df*` `*p*` `Cohen's *g*` `95% CI`  
#>   <chr>            <chr> <chr>        <chr>  <chr> <chr>         <chr>     
#> 1 Before vs. After 72    3.06         1      .08   .25           [.01, .40]

# Test results already computed
apa_htest(t.test(mpg ~ am, data = d))
#> # A tibble: 1 × 5
#>   Variable  `*t*(18.33)` `*p*` `Cohen's *d*` `95% CI`      
#>   <chr>     <chr>        <chr> <chr>         <chr>         
#> 1 mpg by am −3.77        .001  −1.76         [−2.82, −0.67]
apa_htest(list(
  Weight = cor.test(d$mpg, d$wt),
  Displacement = cor.test(d$mpg, d$disp)
))
#> # A tibble: 2 × 6
#>   Variable     `*n*` `*r*` `95% CI`     `*t*(30)` `*p*`
#>   <chr>        <chr> <chr> <chr>        <chr>     <chr>
#> 1 Weight       32    −.87  [−.93, −.74] −9.56     <.001
#> 2 Displacement 32    −.85  [−.92, −.71] −8.75     <.001

# Different tests in one table
tbl_mixed <- apa_htest(d, list(
  t = mpg + qsec ~ am,
  chisq = vs ~ am,
  cor = mpg ~ wt
))
tbl_mixed
#> # A tibble: 4 × 8
#>   Variable Test          Statistic `*df*` `*p*` `Effect size` Value `95% CI`    
#>   <chr>    <chr>         <chr>     <chr>  <chr> <chr>         <chr> <chr>       
#> 1 Mpg      Welch's *t*   "−3.77"   18.33   .001 Cohen's *d*   −1.41 [−2.26, −0.…
#> 2 Qsec     Welch's *t*   " 1.29"   25.53   .21  Cohen's *d*    0.46 [−0.26,  1.…
#> 3 Vs       *&chi;*^2^    " 0.35"    1      .56  Cramér's *V*    .17 [  .00,   .…
#> 4 Mpg      Pearson's *r* ""        30     <.001 *r*            −.87 [ −.93,  −.…
apa_note(tbl_mixed)
#> [1] "Welch's *t* tests compare the groups of Am without assuming equal variances. *N* = 32. Cohen's *d* uses the average of the two groups' variances. Chi-square test of independence with Am. 2 × 2 tables use Yates's continuity correction. Pearson correlation with Wt. CI = confidence interval for the effect size."

# Bayes factors
# \donttest{
if (requireNamespace("BayesFactor", quietly = TRUE)) {
  set.seed(1)
  apa_htest(list(
    Weight = BayesFactor::correlationBF(d$mpg, d$wt),
    Displacement = BayesFactor::correlationBF(d$mpg, d$disp)
  ))
}
#> # A tibble: 2 × 4
#>   Variable     `*&rho;*` `95% CrI`    `BF~10~`  
#>   <chr>        <chr>     <chr>        <chr>     
#> 1 Weight       −.82      [−.90, −.66] 1.33×10^7^
#> 2 Displacement −.79      [−.89, −.62] 2.69×10^6^
# }
```
