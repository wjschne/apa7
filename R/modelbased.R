# Marginal means, contrasts, and slopes tables ----

#' Estimated marginal means, contrasts, and slopes tables
#'
#' Makes APA-style tables of estimated marginal means, contrasts between them
#' (e.g., pairwise comparisons after an ANOVA), and simple slopes (e.g., to
#' probe a moderation effect), computed with the
#' [modelbased](https://easystats.github.io/modelbased/) package.
#'
#' `fit` is either a model or the output of [modelbased::estimate_means()],
#' [modelbased::estimate_contrasts()], or [modelbased::estimate_slopes()].
#' With a model, `by`, `contrast`, `trend`, and the arguments in `...` (e.g.,
#' `p_adjust`) are passed to the modelbased function, so
#' `apa_contrasts(fit, contrast = "group", p_adjust = "holm")` is the same as
#' `apa_contrasts(modelbased::estimate_contrasts(fit, contrast = "group", p_adjust = "holm"))`.
#'
#' `apa_means()` and `apa_contrasts()` also take the output of the
#' [emmeans](https://rvlenth.github.io/emmeans/) package:
#' `emmeans::emmeans()` for means, and `pairs()` or `emmeans::contrast()` for
#' contrasts. From `emmeans::emmeans(fit, pairwise ~ group)`, which has both,
#' each function takes its part. The table keeps the choices made in emmeans:
#' the scale (`type = "response"` gives contrasts of models with a log or
#' logit link as ratios or odds ratios), the confidence level, and the
#' adjustment for multiple comparisons, which emmeans applies to the
#' confidence intervals as well as the *p*-values. [apa_note()] names the
#' methods that were used, which can differ from the one asked for (e.g.,
#' with Holm's method, emmeans adjusts the intervals with the Bonferroni
#' correction). emmeans output does not include the model, so Cohen's *d* is
#' shown only when `sd` is given, and variables are labeled only by `labels`
#' (not by the `"label"` attributes of the data). Output of
#' `emmeans::emtrends()` and `emmeans::eff_size()`, one-sided tests, and
#' equivalence tests are not supported.
#'
#' The functions also take the output of the
#' [marginaleffects](https://marginaleffects.com/) package: `predictions()`
#' and `avg_predictions()` in `apa_means()`, `comparisons()` and
#' `avg_comparisons()` in `apa_contrasts()`, and `slopes()` and `avg_slopes()`
#' in `apa_slopes()`. Tests of hypotheses go in `apa_contrasts()`: estimates
#' computed with a `hypothesis` (e.g., `hypothesis = ~pairwise`), and the
#' output of `hypotheses()`, which can also adjust the tests for multiple
#' comparisons (e.g., `hypotheses(x, multcomp = "holm")`). The names of
#' `hypothesis` label its equations. In equations such as `"b1 = b2"`, the
#' table names the estimates only when they are tested with `hypotheses()`,
#' which keeps them.
#' Comparisons are in parentheses after the variable when the table has
#' several variables (e.g., "Treatment (1 \eqn{-}{-} 0)"). Variables in `by`
#' or `datagrid()` get heading rows, except that slopes of a single variable
#' are labeled by the values of the last one. The estimates and tests are
#' those of marginaleffects, which uses the normal distribution (*z*) even for
#' `lm()` models, unless the degrees of freedom are set (e.g.,
#' `avg_slopes(fit, df = insight::get_df(fit))` gives *t* tests, as in
#' `apa_slopes(fit, trend = "x")`). [apa_note()] says so, and also which cases
#' the estimates were averaged over, the values at which other predictors were
#' held, and whether standard errors are robust. Cohen's *d* is added only for
#' differences between levels of categorical variables, unless
#' `effect_size = TRUE` or `sd` is given.
#'
#' Ratios from marginaleffects go in `apa_contrasts()`: risk ratios (*RR*) and
#' other ratios of averages
#' (`comparison = "lnratioavg", transform = "exp"`), odds ratios
#' (`comparison = "lnoravg", transform = "exp"`, or
#' `type = "link", transform = "exp"` for models with a logit link), and
#' ratios of predictions (`hypothesis = ratio ~ pairwise`). With
#' `comparison = "ratio"`, marginaleffects tests whether ratios are 0, not 1,
#' so the table leaves out those tests, with a warning. The categories of the
#' outcome of ordinal and multinomial models (e.g., `MASS::polr()`,
#' `ordinal::clm()`, and `nnet::multinom()`) get heading rows, or label the
#' rows when there is nothing else to label them. Elasticities, other
#' transformed estimates, models with several outcomes, joint tests,
#' equivalence tests, and the intervals of `inferences()` are not supported.
#' Models with variable names that are not
#' syntactic (e.g., `` `Partner Status` ``) give an error, because
#' marginaleffects computes wrong standard errors for them.
#'
#' Rows are labeled by the levels of the last focal variable (in
#' `apa_means()`), by the levels compared (in `apa_contrasts()`, e.g.,
#' "6 \eqn{-}{-} 4"), or by the levels of the moderator (in `apa_slopes()`).
#' Any other variables in `by` get heading rows, with the rows below them
#' indented. Numeric levels (e.g., values of a continuous moderator) are
#' rounded to 2 decimals.
#'
#' Ordinal and multinomial models (e.g., `MASS::polr()`, `ordinal::clm()`, and
#' `nnet::multinom()`) have estimates for each category of the outcome. Each
#' category is a heading over its rows, or has a row of its own when there is
#' one slope for each. `apa_contrasts()` compares levels within each category,
#' and `p_adjust` adjusts for the comparisons that are shown.
#'
#' If `contrast` is a numeric variable without values (e.g., `contrast = "x"`,
#' not `contrast = "x=[sd]"`) and `by` is given, `apa_contrasts()` compares the
#' slopes of that variable across the levels of `by`. Contrasts that are not
#' between two levels (e.g., `comparison = "poly"`, or `"b1=b2"`) have the
#' names that modelbased gives them.
#'
#' With `transform = TRUE` and a model of a logarithm (e.g.,
#' `lm(log(y) ~ x)`), `apa_means()` shows means on the original scale of the
#' outcome, `apa_contrasts()` shows ratios of those means (e.g., "6 / 4"), and
#' `apa_slopes()` shows the factor by which the outcome is multiplied for a
#' one-unit increase in the predictor. The tests are those of the log scale.
#' For `log(y + 1)`, use `transform = exp` to show ratios of `y + 1`. In
#' models with a log or logit link, `predict = "link", transform = exp` gives
#' ratios or odds ratios. Differences and slopes of other transformations
#' (e.g., `sqrt(y)`) cannot be transformed back.
#'
#' Values set with a modelbased shortcut are named, with the value in
#' parentheses: `"x=[sd]"` (or `"x=[meansd]"`) gives "\eqn{-}{-}1*SD*",
#' "*M*", and "+1*SD*"; `"x=[mad]"` gives "\eqn{-}{-}1*MAD*", "*Mdn*", and
#' "+1*MAD*"; `"x=[fivenum]"` gives "Min", "*Q*~1~", "*Mdn*", "*Q*~3~",
#' and "Max"; `"x=[quartiles]"` gives "*Q*~1~", "*Mdn*", and "*Q*~3~";
#' and `"x=[minmax]"` gives "Min" and "Max". Contrasts between such values
#' (e.g., `contrast = "x=[sd]"`) are labeled by name (e.g.,
#' "+1*SD* \eqn{-}{-} *M*"), and the note gives the values. With a model, a
#' numeric variable named in `by` without values (e.g., `by = "x"`) is set to
#' its mean and 1 *SD* above and below it, as with `by = "x=[sd]"` (rather
#' than the modelbased default of 10 values, which suits plots better than
#' tables).
#'
#' [apa_note()] says what the values are, how the other predictors were held
#' constant, on which scale the estimates are (for models with a link
#' function, such as logistic regression), which level was subtracted from
#' which, and how *p*-values were adjusted for multiple comparisons.
#'
#' In `apa_contrasts()`, contrasts from models of continuous outcomes with an
#' identity link (e.g., `lm()` and `aov()`) get Cohen's *d* with its
#' confidence interval: each difference divided by the model's residual
#' standard deviation (\eqn{\hat{\sigma}}{sigma}), as in
#' `emmeans::eff_size()`. The interval accounts for the uncertainty in
#' \eqn{\hat{\sigma}}{sigma}. For mixed models, there is no single right
#' standard deviation to divide by, so *d* is shown only when it is given with
#' `sd` (e.g., the
#' square root of the sum of the variance components and the residual
#' variance). *d* is not computed for logistic and other generalized linear
#' models.
#'
#' In `apa_slopes()`, when the slope of `trend` depends on a single
#' continuous moderator in `by` through a two-way interaction (e.g.,
#' `lm(y ~ x * m)`), the note gives the Johnson-Neyman intervals (Johnson &
#' Neyman, 1936): the values of the moderator, within its observed range, at
#' which the slope is significant. The boundaries are computed exactly from
#' the coefficients and their covariance matrix (the values of the moderator
#' at which the slope's test statistic equals its critical value), with *t*
#' and the residual degrees of freedom for `lm()` models and for generalized
#' linear models whose dispersion is estimated (e.g., Gamma), and the normal
#' distribution for other models (e.g., mixed models, and logistic and Poisson
#' regression). For models with a link function (e.g., `glm()`,
#' `lme4::glmer()`, and `glmmTMB::glmmTMB()`), the intervals are computed on
#' the link scale (e.g., log odds), where the slope depends linearly on the
#' moderator, and the note says so. The slopes in the table may be on the
#' response scale, where their tests can differ. The intervals are not
#' computed for models with several linear predictors (e.g., ordinal,
#' multinomial, or zero-inflated models), or when the slope also depends on
#' other variables (e.g., a three-way interaction).
#'
#' Bayesian models are not yet supported.
#'
#' @section Several outcomes:
#' All three functions take a list of models, one for each outcome. Each
#' outcome is a heading over its rows, or has a row of its own if there is only
#' one contrast or one slope. The outcomes have the names of the list, or else
#' the names of the models' outcomes.
#'
#' In `apa_means()` and `apa_slopes()`, `outcomes = "columns"` puts the outcomes
#' side by side, with only the mean and its standard error, or the slope, its
#' standard error, and its *p*-value. The models must then have the same rows.
#' If values such as 1 *SD* above the mean differ because the outcomes have
#' different cases, the note gives the values for each outcome. In
#' `apa_contrasts()`, `contrasts = "columns"` puts the contrasts side by side,
#' with a row for each outcome, and shows only the difference, *d*, and the
#' *p*-value.
#'
#' The estimates and tests are those of each model alone. `p_adjust` adjusts
#' within each outcome, not for the number of outcomes, and `letters` compares
#' means within each outcome, as the note says. The models must have estimates
#' of the same kind (e.g., not means in one and probabilities in another). In
#' [apa_text()], name the outcome first (e.g., `c("Speed", "B - A")`).
#'
#' @section Letters:
#' With `letters = TRUE`, `apa_means()` puts superscript letters after the
#' means. Two means that share a letter do not differ significantly
#' (*p* > `letters_alpha`), and two means that do not share a letter do. The tests are
#' those of `apa_contrasts()` with the same arguments, where the last
#' variable in `by` is the `contrast`. Means are compared only with the others
#' under the same heading, and the letters start again at a under each
#' heading. The tests are not adjusted for multiple comparisons unless
#' `p_adjust` is given. With headings, `p_adjust = "tukey"` adjusts for the
#' comparisons under each heading, and most other methods (e.g., `"holm"`)
#' adjust for all of the comparisons in the table.
#'
#' Sharing a letter does not show that two means are equal. To show that a
#' difference is too small to matter, use an equivalence test. Letters are
#' not available for continuous variables or for models with outcome
#' categories (e.g., ordinal and multinomial models).
#'
#' @section Equivalence tests:
#' With `equivalence`, `apa_contrasts()` adds a test of whether each difference
#' is too small to matter: two one-sided tests (Schuirmann, 1987; Lakens,
#' 2017) of whether it is above the lower bound and below the upper bound. The
#' column *p*~equiv~ has the larger of their two *p*-values, so a small value
#' supports equivalence. Choose the bounds before seeing the data. The bounds
#' apply to every contrast, so the contrasts must be of one variable.
#'
#' The bounds are in the units of the differences. For ratios (e.g., odds
#' ratios), they are ratios: `1.25` means ratios between 1/1.25 = 0.80 and
#' 1.25, tested on the log scale. With `equivalence_units = "sd"`, they are
#' multiplied by the standard deviation that Cohen's *d* uses (the residual
#' standard deviation, or `sd`), and the interval of *d* is that of the
#' difference divided by it. These tests are approximate when the standard
#' deviation is estimated from the data. With bounds in raw units, *d* is
#' shown only with `effect_size = TRUE` or `sd`.
#'
#' The confidence intervals are 90% intervals, unless `ci` is given, also when
#' `fit` is output of modelbased, emmeans, or marginaleffects. A 90% interval
#' is inside the bounds exactly when *p*~equiv~ is less than .05. Neither the
#' equivalence tests nor these intervals are adjusted for multiple
#' comparisons, even when the other *p*-values are. Showing that all of the
#' differences are too small to matter needs no adjustment, but claims about
#' some of them do.
#'
#' @param fit a model, or output of [modelbased::estimate_means()] (for
#'   `apa_means()`), [modelbased::estimate_contrasts()] (for
#'   `apa_contrasts()`), or [modelbased::estimate_slopes()] (for
#'   `apa_slopes()`). `apa_means()` and `apa_contrasts()` also take
#'   `emmGrid` objects from the emmeans package, and all three take the output
#'   of the marginaleffects package (see Details). Can also be
#'   a list of any of these, one for each of several outcomes (e.g.,
#'   `list(Speed = fit1, Accuracy = fit2)`; see **Several outcomes**).
#' @param by variables whose levels (or values) the estimates are computed at
#'   (e.g., `by = Species`, `by = c(am, cyl)`, `by = "hp=[sd]"`, or
#'   `by = list(hp = "[sd]")`). Variable
#'   names can be quoted or unquoted, but values (e.g., `"hp=[fivenum]"`) must
#'   be quoted. In `apa_means()` and `apa_slopes()`, the last variable labels
#'   the rows and the others get heading rows; in `apa_contrasts()`, all of
#'   them get heading rows. Passed to the modelbased function.
#' @param contrast variable whose levels (or values) are compared (e.g.,
#'   `contrast = cyl`), quoted or unquoted. Passed to
#'   [modelbased::estimate_contrasts()].
#' @param trend continuous predictor whose slopes are estimated (e.g., `trend = wt`),
#'   quoted or unquoted. For the slopes of a curve (e.g., `y ~ x + I(x^2)`), put
#'   the predictor in `by`, too, with the values at which its slope is estimated
#'   (e.g., `trend = "x", by = "x = c(1, 5, 10)"`). Passed to
#'   [modelbased::estimate_slopes()].
#' @param ... other arguments passed to the modelbased function when `fit` is a
#'   model (e.g., `p_adjust = "holm"`, `predict = "link"`, or
#'   `estimate = "average"`)
#' @param letters in `apa_means()`, whether to mark which means differ with
#'   superscript letters (see **Letters**). The default is `FALSE`. Needs a
#'   model.
#' @param letters_alpha in `apa_means()`, the significance level of the tests
#'   that `letters` shows. The default is .05. It does not depend on `ci`.
#' @param p_adjust in `apa_means()`, how the *p*-values of the tests that
#'   `letters` shows are adjusted for multiple comparisons (e.g., `"tukey"` or
#'   `"holm"`), as in [modelbased::estimate_contrasts()]. The default is
#'   `"none"`. In `apa_contrasts()`, `p_adjust` is given in `...`.
#' @param outcomes in `apa_means()` and `apa_slopes()` with a list of models,
#'   whether the outcomes are in `"rows"` (default), under headings, or side by
#'   side in `"columns"`
#' @param starred columns to which significance stars are added (e.g., `"p"`
#'   or `"Estimate"`)
#' @param bolded columns that are bolded when *p* \eqn{\le}{<=} .05
#' @param column_formats [column_formats()] object. If `NULL` (default), the
#'   defaults are used. The estimate column is named `"Estimate"`.
#' @param johnson_neyman in `apa_slopes()`, whether the note gives the
#'   Johnson-Neyman intervals. If `NULL` (default), they are given when they
#'   can be computed (see Details). If `TRUE`, an error is given when they
#'   cannot be computed.
#' @param effect_size in `apa_contrasts()`, whether to add Cohen's *d* and its
#'   confidence interval. If `NULL` (default), *d* is added when it can be
#'   computed (models of continuous outcomes with an identity link, such as
#'   `lm()`, or any model when `sd` is given). If `TRUE`, an error is given
#'   when it cannot be computed.
#' @param sd in `apa_contrasts()`, the standard deviation that differences are
#'   divided by to compute Cohen's *d*. If `NULL` (default), the model's
#'   residual standard deviation is used (not for mixed models or emmeans
#'   output).
#' @param equivalence in `apa_contrasts()`, equivalence bounds: a single number
#'   *x* for \eqn{-x} and \eqn{x} (for ratios, 1/*x* and *x*), or two numbers
#'   for the lower and upper bounds (e.g., `c(-1, 3)`). `NULL` (default) means
#'   no equivalence tests. See **Equivalence tests**.
#' @param equivalence_units units of the bounds: `"raw"` (default) for the
#'   units of the differences, or `"sd"` for standard deviations (i.e., bounds
#'   of Cohen's *d*)
#' @param contrasts in `apa_contrasts()` with a list of models, whether the
#'   contrasts are in `"rows"` (default) or side by side in `"columns"` (not
#'   with `by`)
#' @param format_variable_names if `TRUE` (default), variable names are
#'   formatted (e.g., `"Sepal.Length"` becomes "Sepal length"). Factor levels
#'   are shown as they are.
#' @param labels named character vector of variable labels, named by the
#'   variables (e.g., `c(negemot = "Negative emotions")`), used as written
#'   in the table, headings, and note, whether or not other names are
#'   formatted. They are added to the default labels set with
#'   [apa7_defaults()] (`labels`, or the `labels` of `column_formats`), and
#'   replace them for the variables they name.
#'
#' @references
#' Benjamini, Y., & Hochberg, Y. (1995). Controlling the false discovery
#' rate: A practical and powerful approach to multiple testing. *Journal of the
#' Royal Statistical Society: Series B (Methodological), 57*(1), 289--300.
#' \doi{10.1111/j.2517-6161.1995.tb02031.x}
#'
#' Holm, S. (1979). A simple sequentially rejective multiple test
#' procedure. *Scandinavian Journal of Statistics, 6*(2), 65--70.
#'
#' Johnson, P. O., & Neyman, J. (1936). Tests of certain linear hypotheses
#' and their application to some educational problems. *Statistical Research
#' Memoirs, 1*, 57--93.
#'
#' Kramer, C. Y. (1956). Extension of multiple range tests to group means
#' with unequal numbers of replications. *Biometrics, 12*(3), 307--310.
#' \doi{10.2307/3001469}
#'
#' Lakens, D. (2017). Equivalence tests: A practical primer for *t* tests,
#' correlations, and meta-analyses. *Social Psychological and Personality
#' Science, 8*(4), 355--362. \doi{10.1177/1948550617697177}
#'
#' Schuirmann, D. J. (1987). A comparison of the two one-sided tests procedure
#' and the power approach for assessing the equivalence of average
#' bioavailability. *Journal of Pharmacokinetics and Biopharmaceutics, 15*(6),
#' 657--680. \doi{10.1007/BF01068419}
#'
#' Tukey, J. W. (1994). The problem of multiple comparisons. In H. I.
#' Braun (Ed.), *The collected works of John W. Tukey: Vol. VIII. Multiple
#' comparisons, 1948--1983* (pp. 1--300). Chapman & Hall.
#' @returns `apa7_tbl` (tibble)
#' @export
#' @examples
#' if (requireNamespace("modelbased", quietly = TRUE) &&
#'     requireNamespace("marginaleffects", quietly = TRUE)) {
#'   fit <- lm(Sepal.Width ~ Species * Sepal.Length, data = iris)
#'
#'   # Means of each species, with sepal length held at its mean
#'   apa_means(fit, by = "Species")
#'
#'   # Letters show which species differ
#'   apa_means(fit, by = "Species", letters = TRUE, p_adjust = "tukey")
#'
#'   # Pairwise comparisons, with Holm-adjusted p-values
#'   apa_contrasts(fit, contrast = "Species", p_adjust = "holm")
#'
#'   # Do any two species differ by less than 0.5?
#'   apa_contrasts(fit, contrast = "Species", equivalence = .5)
#'
#'   # Contrasts of two outcomes, in rows and side by side
#'   fits <- list(
#'     lm(Sepal.Width ~ Species, data = iris),
#'     lm(Sepal.Length ~ Species, data = iris)
#'   )
#'   apa_contrasts(fits, contrast = "Species")
#'   apa_contrasts(fits, contrast = "Species", contrasts = "columns")
#'
#'   # Means of two outcomes, side by side
#'   apa_means(fits, by = "Species", outcomes = "columns")
#'
#'   # Simple slopes of sepal length in each species
#'   apa_slopes(fit, trend = "Sepal.Length", by = "Species")
#'
#'   # The output of modelbased works, too
#'   modelbased::estimate_contrasts(fit, contrast = "Species") |>
#'     apa_contrasts() |>
#'     apa_note()
#' }
#'
#' # The output of emmeans works, too
#' if (requireNamespace("emmeans", quietly = TRUE)) {
#'   fit <- lm(Sepal.Width ~ Species + Sepal.Length, data = iris)
#'   means <- emmeans::emmeans(fit, "Species")
#'   apa_means(means)
#'   apa_contrasts(pairs(means))
#' }
#'
#' # Average slopes and comparisons from marginaleffects
#' if (requireNamespace("marginaleffects", quietly = TRUE)) {
#'   fit <- glm(am ~ wt + vs, family = binomial, data = mtcars)
#'   apa_slopes(marginaleffects::avg_slopes(fit))
#'   apa_contrasts(marginaleffects::avg_comparisons(fit, variables = "vs"))
#'
#'   # Predictions, and tests of the differences between them
#'   predictions <- marginaleffects::avg_predictions(fit, by = "vs")
#'   apa_means(predictions)
#'   apa_contrasts(marginaleffects::hypotheses(predictions, ~pairwise))
#'
#'   # Risk ratios
#'   apa_contrasts(marginaleffects::avg_comparisons(
#'     fit,
#'     variables = "vs",
#'     comparison = "lnratioavg",
#'     transform = "exp"
#'   ))
#' }
apa_means <- function(
  fit,
  by = NULL,
  ...,
  letters = FALSE,
  letters_alpha = .05,
  p_adjust = "none",
  outcomes = c("rows", "columns"),
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  format_variable_names = TRUE,
  labels = NULL
) {
  outcomes <- match.arg(outcomes)
  if (!isTRUE(letters) && !isFALSE(letters)) {
    cli::cli_abort("{.arg letters} must be {.code TRUE} or {.code FALSE}.")
  }
  if (letters && (inherits(fit, "data.frame") || is_emmeans_output(fit) || is_marginaleffects_output(fit))) {
    cli::cli_abort(c(
      "{.code letters = TRUE} needs the model, because the output of other packages does not have the tests.",
      i = "Give the model instead (e.g., {.code apa_means(fit, by = \"condition\", letters = TRUE)})."
    ))
  }
  if (!letters && !missing(p_adjust)) {
    cli::cli_abort(c(
      "{.arg p_adjust} adjusts the tests that {.arg letters} shows, so it needs {.code letters = TRUE}.",
      i = "{.fn apa_contrasts} shows the tests themselves."
    ))
  }
  if (!letters && !missing(letters_alpha)) {
    cli::cli_abort("{.arg letters_alpha} is the significance level of the tests that {.arg letters} shows, so it needs {.code letters = TRUE}.")
  }
  if (!is.numeric(letters_alpha) || length(letters_alpha) != 1 || !isTRUE(letters_alpha > 0 && letters_alpha < 1)) {
    cli::cli_abort("{.arg letters_alpha} must be a number between 0 and 1 (e.g., {.code .01}).")
  }
  # A model for each of several outcomes (R/modelbased_outcomes.R)
  if (is_outcome_list(fit)) {
    by <- rlang::enquo(by)
    args <- rlang::enquos(...)
    check_unknown_arguments(names(args), "apa_means")
    letter_args <- if (letters) {
      list(letters = TRUE, letters_alpha = letters_alpha, p_adjust = p_adjust)
    }
    return(estimate_outcomes(
      fit,
      \(model) {
        rlang::inject(apa_means(
          model,
          by = !!by,
          !!!args,
          !!!letter_args,
          column_formats = column_formats,
          format_variable_names = format_variable_names,
          labels = labels
        ))
      },
      what = "means",
      layout = outcomes,
      starred = starred,
      bolded = bolded
    ))
  }
  stop_single_outcome(outcomes, "apa_means(list(fit1, fit2), by = \"group\", outcomes = \"columns\")")
  local_call_labels(labels, column_formats, fit)
  x <- modelbased_call(fit, "estimate_means", list(by = rlang::enquo(by)), ...)
  contrasts <- if (letters) {
    mean_letter_contrasts(x, fit, args = rlang::enquos(..., p_adjust = p_adjust))
  }
  modelbased_table(
    x,
    kind = "means",
    letter_contrasts = contrasts,
    letters_alpha = letters_alpha,
    starred = starred,
    bolded = bolded,
    column_formats = column_formats,
    format_variable_names = format_variable_names
  )
}

#' @rdname apa_means
#' @export
apa_contrasts <- function(
  fit,
  contrast = NULL,
  by = NULL,
  ...,
  effect_size = NULL,
  sd = NULL,
  equivalence = NULL,
  equivalence_units = c("raw", "sd"),
  contrasts = c("rows", "columns"),
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  format_variable_names = TRUE,
  labels = NULL
) {
  equivalence_units <- match.arg(equivalence_units)
  contrasts <- match.arg(contrasts)
  # A model for each of several outcomes (R/modelbased_outcomes.R)
  if (is_outcome_list(fit)) {
    contrast <- rlang::enquo(contrast)
    by <- rlang::enquo(by)
    args <- rlang::enquos(...)
    check_unknown_arguments(names(args), "apa_contrasts")
    return(contrast_outcomes(
      fit,
      \(model) {
        rlang::inject(apa_contrasts(
          model,
          contrast = !!contrast,
          by = !!by,
          !!!args,
          effect_size = effect_size,
          sd = sd,
          equivalence = equivalence,
          equivalence_units = equivalence_units,
          column_formats = column_formats,
          format_variable_names = format_variable_names,
          labels = labels
        ))
      },
      contrasts = contrasts,
      starred = starred,
      bolded = bolded
    ))
  }
  if (contrasts == "columns") {
    cli::cli_abort(c(
      "{.code contrasts = \"columns\"} needs a list of models, one for each outcome.",
      i = "For example, {.code apa_contrasts(list(fit1, fit2), contrast = \"group\", contrasts = \"columns\")}."
    ))
  }
  local_call_labels(labels, column_formats, fit)
  if (!is.null(effect_size) && !(isTRUE(effect_size) || isFALSE(effect_size))) {
    cli::cli_abort("{.arg effect_size} must be {.code NULL}, {.code TRUE}, or {.code FALSE}.")
  }
  if (!is.null(sd) && !(is.numeric(sd) && length(sd) == 1 && !is.na(sd) && sd > 0)) {
    cli::cli_abort("{.arg sd} must be {.code NULL} or a single positive number.")
  }
  args <- rlang::enquos(...)
  equivalence_level <- NULL
  if (!is.null(equivalence)) {
    # apa7 computes the intervals that match the equivalence tests
    equivalence_level <- equivalence_ci(rlang::eval_tidy(args[["ci"]]))
    args <- args[names(args) != "ci"]
    if (equivalence_units == "sd" && isFALSE(effect_size)) {
      cli::cli_abort(
        "With {.code equivalence_units = \"sd\"}, the table shows Cohen's {.emph d}, so {.arg effect_size} cannot be {.code FALSE}."
      )
    }
  }
  x <- modelbased_call(
    fit,
    "estimate_contrasts",
    list(contrast = rlang::enquo(contrast), by = rlang::enquo(by)),
    !!!args
  )
  modelbased_table(
    x,
    kind = "contrasts",
    starred = starred,
    bolded = bolded,
    column_formats = column_formats,
    format_variable_names = format_variable_names,
    effect_size = effect_size,
    sd = sd,
    equivalence = equivalence,
    equivalence_units = equivalence_units,
    equivalence_level = equivalence_level
  )
}

#' @rdname apa_means
#' @export
apa_slopes <- function(
  fit,
  trend = NULL,
  by = NULL,
  ...,
  johnson_neyman = NULL,
  outcomes = c("rows", "columns"),
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  format_variable_names = TRUE,
  labels = NULL
) {
  outcomes <- match.arg(outcomes)
  if (!is.null(johnson_neyman) && !(isTRUE(johnson_neyman) || isFALSE(johnson_neyman))) {
    cli::cli_abort("{.arg johnson_neyman} must be {.code NULL}, {.code TRUE}, or {.code FALSE}.")
  }
  # A model for each of several outcomes (R/modelbased_outcomes.R)
  if (is_outcome_list(fit)) {
    trend <- rlang::enquo(trend)
    by <- rlang::enquo(by)
    args <- rlang::enquos(...)
    check_unknown_arguments(names(args), "apa_slopes")
    return(estimate_outcomes(
      fit,
      \(model) {
        rlang::inject(apa_slopes(
          model,
          trend = !!trend,
          by = !!by,
          !!!args,
          johnson_neyman = johnson_neyman,
          column_formats = column_formats,
          format_variable_names = format_variable_names,
          labels = labels
        ))
      },
      what = "slopes",
      layout = outcomes,
      starred = starred,
      bolded = bolded
    ))
  }
  stop_single_outcome(outcomes, "apa_slopes(list(fit1, fit2), trend = \"x\", outcomes = \"columns\")")
  local_call_labels(labels, column_formats, fit)
  x <- modelbased_call(fit, "estimate_slopes", list(trend = rlang::enquo(trend), by = rlang::enquo(by)), ...)
  modelbased_table(
    x,
    kind = "slopes",
    starred = starred,
    bolded = bolded,
    column_formats = column_formats,
    format_variable_names = format_variable_names,
    johnson_neyman = johnson_neyman
  )
}

# Computing modelbased output ----

#' modelbased output, computed from a model if needed, with numeric
#' variables named in `by` without values set to their mean and 1 SD above
#' and below it
#' @keywords internal
#' @noRd
modelbased_call <- function(x, fun, variable_args, ..., call = rlang::caller_env()) {
  args <- rlang::enquos(...)
  # Variable arguments that were given
  variable_args <- Filter(\(q) !rlang::quo_is_null(q), variable_args)
  stop_modelbased_pooled(x, fun, call = call)
  package <- if (is_emmeans_output(x)) "emmeans" else if (is_marginaleffects_output(x)) "marginaleffects"
  if (!is.null(package)) {
    if (length(args) > 0 || length(variable_args) > 0) {
      ignored <- c(names(variable_args), names(args)[nzchar(names(args))])
      cli::cli_warn(
        "{cli::qty(length(ignored))}Argument{?s} {.arg {ignored}} {?is/are} ignored because {.arg fit} is already output of {.pkg {package}}.",
        call = call
      )
    }
    read <- if (package == "emmeans") emmeans_estimates else marginaleffects_estimates
    return(read(x, fun, call = call))
  }
  if (inherits(x, "data.frame")) {
    # modelbased output: the arguments are not evaluated, because unquoted
    # variable names cannot be found without the model's data
    if ((length(args) > 0 || length(variable_args) > 0) && inherits(x, fun)) {
      cli::cli_warn(
        "Arguments in {.arg ...} are ignored because {.arg fit} is already output of {.fn modelbased::{fun}}.",
        call = call
      )
    }
    return(modelbased_estimates(x, fun, call = call))
  }
  check_unknown_arguments(
    names(args),
    sub("^estimate", "apa", fun),
    frame = sys.parent(),
    call = call
  )
  data <- tryCatch(
    insight::get_data(x, verbose = FALSE),
    error = function(e) NULL
  )
  variables <- if (is.null(data)) character(0) else colnames(data)
  # by, contrast, and trend take quoted or unquoted variable names
  values <- lapply(variable_args, modelbased_variable_names, variables = variables)
  values <- c(values, lapply(args, rlang::eval_tidy))
  check_vcov(values$vcov, call = call)
  if (!"ci" %in% names(values) && default_ci() != .95) {
    values$ci <- default_ci()
  }
  # Named lists (e.g., list(x = "[sd]")) become strings (e.g., "x=[sd]"),
  # which modelbased handles in all of its functions
  for (arg in intersect(c("by", "contrast"), names(values))) {
    values[[arg]] <- modelbased_spec_strings(values[[arg]])
  }
  if (!is.null(values$by)) {
    values$by <- modelbased_numeric_by(data, values$by, factors = model_factors(x))
  }
  # marginaleffects computes wrong standard errors (0 or NA) when variable
  # names are not syntactic (e.g., `Partner Status`), so the model is refit
  # with syntactic names, and the original names are restored in the table
  renamed <- modelbased_syntactic_model(x, data, call = call)
  if (!is.null(renamed)) {
    x <- renamed$model
    for (arg in intersect(c("by", "contrast", "trend"), names(values))) {
      values[[arg]] <- modelbased_rename_specs(values[[arg]], renamed$names)
    }
  }
  if (fun == "estimate_slopes") {
    check_slope_trend(x, if (is.null(renamed)) data else NULL, values$trend, call = call)
  }
  out <- do.call(modelbased_estimates, c(list(x, fun), values, list(call = call)))
  if (fun != "estimate_means" && !is.null(values$transform) && !isFALSE(values$transform)) {
    # modelbased leaves out the tests of contrasts that it back-transforms
    if (!any(c("t", "z") %in% colnames(out))) {
      plain <- values
      plain$transform <- NULL
      plain <- do.call(modelbased_estimates, c(list(x, fun), plain, list(call = call)))
      for (stat in intersect(c("t", "z"), colnames(plain))) {
        if (nrow(plain) == nrow(out) && isTRUE(all.equal(plain$p, out$p))) {
          out[[stat]] <- plain[[stat]]
        }
      }
    }
  }
  # The transformation and scale of slopes. modelbased records functions as
  # TRUE.
  if (!is.null(values$transform)) {
    attr(out, "transform") <- values$transform
  }
  attr(out, "apa7_vcov") <- list(vcov = values$vcov)
  if (is.null(attr(out, "predict", exact = TRUE)) && is.character(values$predict)) {
    attr(out, "predict") <- values$predict
  }
  if (!is.null(renamed)) {
    # Syntactic names, named by the original names
    attr(out, "apa7_original_names") <- stats::setNames(names(renamed$names), renamed$names)
  }
  out
}

#' The `vcov` that modelbased output was computed with
#'
#' Output that the user computed has only the call, in which `vcov` can be the
#' name of a variable.
#' @param a attributes of modelbased output
#' @param info modelbased model information
#' @returns list with `vcov`, which is `NA` if it is not known, and `NULL` for
#'   the model's own standard errors
#' @keywords internal
#' @noRd
modelbased_se <- function(a, info) {
  if (isTRUE(info$is_bayesian)) {
    return(list())
  }
  vcov <- if (!is.null(a[["apa7_vcov"]])) {
    a[["apa7_vcov"]]$vcov
  } else {
    given <- as.list(a[["call"]])[["vcov"]]
    if (is.symbol(given) || (is.call(given) && !identical(given[[1]], quote(`~`)))) {
      NA
    } else if (is.call(given)) {
      stats::as.formula(given)
    } else {
      given
    }
  }
  if (isTRUE(vcov)) {
    vcov <- NULL
  }
  list(vcov = vcov)
}

#' Names that marginaleffects has for heteroskedasticity-consistent estimators
#' @keywords internal
#' @noRd
marginaleffects_hc <- function(vcov) {
  if (is.character(vcov) && length(vcov) == 1) {
    switch(vcov, robust = , HC = "HC3", stata = "HC1", vcov)
  } else {
    vcov
  }
}

#' Covariance matrix of the coefficients, from `vcov` of modelbased
#' @returns matrix, or `NULL` if it cannot be computed
#' @keywords internal
#' @noRd
modelbased_varcov <- function(model, vcov) {
  if (is.character(vcov) && identical(tolower(vcov), "satterthwaite")) {
    # Only the degrees of freedom differ
    return(as.matrix(insight::get_varcov(model, component = "conditional", verbose = FALSE)))
  }
  if (!is.matrix(vcov) && !is.function(vcov) && !inherits(vcov, "formula") && !is.character(vcov)) {
    return(NULL)
  }
  vcov <- marginaleffects_hc(vcov)
  tryCatch({
    clustered <- cluster_vcov(list(model), vcov)
    V <- if (is.null(clustered)) model_vcov(model, vcov) else model_vcov(model, clustered$vcov, clustered$vcov_args)
    if (!is.null(colnames(V))) V
  }, error = function(e) NULL)
}

#' Note sentence about the standard errors of modelbased output
#' @param se list from `modelbased_se()`
#' @param label function that gives the labels of variables
#' @keywords internal
#' @noRd
modelbased_se_sentence <- function(se, label) {
  vcov <- marginaleffects_hc(se$vcov)
  if (is.null(vcov)) {
    return(NULL)
  }
  marginaleffects_vcov_sentence(list(
    # (0 is a matrix, function, or what the call does not tell)
    vcov = if (is.character(vcov)) vcov else 0,
    clusters = if (inherits(vcov, "formula")) label(all.vars(vcov))
  ))
}

#' Stop if a slope is asked of a variable that has none
#'
#' modelbased gives a slope of 0 for a variable that is not in the model, and
#' differences between groups, without their names, for a factor.
#' @param model a model
#' @param data the model's data, or `NULL`
#' @param trend `trend` argument of apa_slopes()
#' @keywords internal
#' @noRd
check_slope_trend <- function(model, data, trend, call = rlang::caller_env()) {
  if (!is.character(trend)) {
    return(invisible(NULL))
  }
  trend <- trimws(sub("[=[].*$", "", trend))
  predictors <- tryCatch(
    insight::find_predictors(model, effects = "all", component = "all", flatten = TRUE, verbose = FALSE),
    error = function(e) NULL
  )
  unknown <- setdiff(trend, predictors)
  if (length(predictors) > 0 && length(unknown) > 0) {
    cli::cli_abort(c(
      "{.arg trend} must be a predictor of the model, and {.val {unknown}} {?is/are} not.",
      i = "The predictors are {.val {predictors}}."
    ), call = call)
  }
  categorical <- trend[vapply(trend, \(v) {
    v %in% model_factors(model) || (!is.null(data[[v]]) && !is.numeric(data[[v]]))
  }, logical(1))]
  if (length(categorical) > 0) {
    cli::cli_abort(c(
      "{.val {categorical}} {?is/are} categorical, so {?it has/they have} no slope.",
      i = "To compare groups, use {.code apa_contrasts(fit, contrast = \"{categorical[1]}\")}."
    ), call = call)
  }
  invisible(NULL)
}

#' What differences or slopes are after the transformation in `transform`
#'
#' Differences of logarithms become ratios. Differences on other scales (e.g.,
#' of square roots) have no meaning after they are transformed back.
#' @param a attributes of modelbased output
#' @param info modelbased model information
#' @param kind `"contrasts"` or `"slopes"`
#' @returns `NULL` when the values were not transformed, otherwise a list with
#'   `coef_name`, the name of the values (`NULL` for differences in other
#'   units), and `scale`, the scale of the tests
#' @keywords internal
#' @noRd
modelbased_transformation <- function(a, info, kind, call = rlang::caller_env()) {
  transform <- a[["transform"]]
  if (is.null(transform) || isFALSE(transform)) {
    return(NULL)
  }
  given <- !isTRUE(transform)
  inverse <- if (is.character(transform)) {
    match.fun(transform)
  } else if (is.function(transform)) {
    transform
  } else {
    tryCatch(
      insight::get_transformation(a[["model"]], verbose = FALSE)$inverse,
      error = function(e) NULL
    )
  }
  # The function's values show what it does to differences
  values <- tryCatch(
    suppressWarnings(as.numeric(inverse(c(0, 1, 2, 3)))),
    error = function(e) NULL
  )
  if (length(values) != 4 || !all(is.finite(values))) {
    values <- c(0, 0, 0, 1)
  }
  same <- \(x, y) isTRUE(all.equal(x, y))
  if (same(values, c(0, 1, 2, 3))) {
    return(NULL)
  }
  link <- if (is.null(info$link_function)) "identity" else info$link_function
  if (same(values[1], 1) && same(values[2] * values[3], values[4])) {
    # An exponential function
    predict <- a[["predict"]]
    on_link <- link == "identity" || is.null(predict) || identical(predict, "link")
    if (!on_link || !link %in% c("identity", "log", "logit")) {
      cli::cli_abort(c(
        "The {kind} cannot be exponentiated, because they are not on a log scale.",
        i = if (link %in% c("log", "logit")) "For ratios, use {.code predict = \"link\"} with {.arg transform}."
      ), call = call)
    }
    base <- outcome_log_base(a[["model"]])
    if (link == "identity" && !is.null(base) && !same(values[2], base)) {
      cli::cli_abort(c(
        if (is.na(base)) {
          "The {kind} cannot be exponentiated, because the outcome is not a logarithm."
        } else {
          "The function in {.arg transform} does not undo the logarithm of the outcome, which has base {signif(base, 4)}."
        },
        i = if (!is.na(base)) "For ratios, use {.code transform = \\(x) {if (same(base, exp(1))) 'exp(x)' else paste0(signif(base, 4), '^x')}}."
      ), call = call)
    }
    return(list(
      coef_name = if (link == "logit") "Odds ratio" else "Ratio",
      scale = if (link == "logit") "log odds" else "log"
    ))
  }
  if (same(values[1], 0) && same(values[2] + values[3], values[4])) {
    # Other units (e.g., percentages)
    return(list(coef_name = NULL, other = TRUE))
  }
  if (given) {
    return(list(coef_name = "Estimate"))
  }
  term <- tryCatch(insight::find_terms(a[["model"]])$response, error = function(e) NULL)
  base <- outcome_log_base(a[["model"]])
  what <- if (kind == "contrasts") "Differences" else "Slopes"
  cli::cli_abort(c(
    "{what}{if (length(term) == 1) paste0(' of `', term, '`') else ''} cannot be transformed back to the scale of the outcome.",
    i = "Leave out {.arg transform} to show them on the scale of the model.",
    i = if (isTRUE(same(base, exp(1)))) "For ratios, use {.code transform = exp}.",
    i = if (kind == "contrasts") "{.fn apa_means} can show means that are transformed back."
  ), call = call)
}

#' What the function in `transform` did to means
#' @param a attributes of modelbased output
#' @param info modelbased model information
#' @returns `"link"` if it is the inverse of the model's link function,
#'   `"other"` if it does not give means in the units of the outcome, or `NULL`
#'   if they are in its units
#' @keywords internal
#' @noRd
modelbased_means_transformation <- function(a, info) {
  transform <- a[["transform"]]
  if (is.null(transform) || is.logical(transform)) {
    return(NULL)
  }
  x <- c(-1.5, -0.5, 0.2, 0.9)
  values <- \(f) tryCatch(suppressWarnings(as.numeric(f(x))), error = function(e) NULL)
  given <- values(match.fun(transform))
  if (isTRUE(all.equal(given, x))) {
    return(NULL)
  }
  link <- info$link_function %||% "identity"
  inverse <- tryCatch(
    if (link != "identity" && identical(a[["predict"]], "link")) {
      stats::make.link(link)$linkinv
    } else {
      insight::get_transformation(a[["model"]], verbose = FALSE)$inverse
    },
    error = function(e) NULL
  )
  if (is.null(inverse) || !isTRUE(all.equal(given, values(inverse)))) {
    "other"
  } else if (link != "identity") {
    "link"
  }
}

#' Base of the logarithm in the outcome of a model
#' @param model a model, or `NULL`
#' @returns the base, `NA` if the outcome is computed in some other way, or
#'   `NULL` if it is a variable (which may be a logarithm) or is not known
#' @keywords internal
#' @noRd
outcome_log_base <- function(model) {
  term <- tryCatch(str2lang(insight::find_terms(model)$response), error = function(e) NULL)
  if (!is.call(term)) {
    return(NULL)
  }
  f <- deparse1(term[[1]])
  if (f == "log1p") {
    return(exp(1))
  }
  if (!f %in% c("log", "log2", "log10")) {
    return(NA_real_)
  }
  term[[2]] <- exp(1)
  tryCatch(exp(1 / eval(term, baseenv())), error = function(e) NULL)
}

#' Outcome of modelbased output, with its transformation (e.g., `log(y)`)
#'
#' Estimates that were transformed back are of the variable itself. Outcomes
#' that are categories (e.g., `status == 2`) keep the variable's name.
#' @param a attributes of modelbased output
#' @param transformation output of modelbased_transformation()
#' @param other whether means were transformed, but not to the variable's units
#' @keywords internal
#' @noRd
modelbased_response <- function(a, transformation = NULL, other = FALSE) {
  response <- a[["response"]]
  ratio <- isTRUE(transformation$coef_name == "Ratio")
  back_transformed <- !is.null(a[["transform"]]) && !isFALSE(a[["transform"]]) &&
    is.null(transformation) && !other
  if (length(response) != 1 || is.null(a[["model"]]) || back_transformed) {
    return(response)
  }
  term <- tryCatch(insight::find_terms(a[["model"]])$response, error = function(e) NULL)
  categories <- "^(cbind|factor|ordered|as[._][a-z]+)\\(|[=<>]|%in%|Surv\\("
  if (length(term) != 1 || grepl(categories, term)) {
    return(response)
  }
  # Models refit with syntactic names
  original <- a[["apa7_original_names"]]
  for (name in names(original)) {
    term <- gsub(name, original[[name]], term, fixed = TRUE)
  }
  # Ratios are of what is in the logarithm (e.g., y + 1 in log(y + 1))
  if (ratio && grepl("^log[0-9a-z]*\\(", term)) {
    inside <- tryCatch(deparse1(str2lang(term)[[2]]), error = function(e) response)
    if (grepl("^log1p", term)) paste(inside, "+ 1") else inside
  } else {
    term
  }
}

#' The model refit with syntactic variable names
#'
#' @param model a model
#' @param data the model's data
#' @returns `NULL` if all of the model's variables have syntactic names (or the
#'   model cannot be refit), otherwise a list with the refit `model` and
#'   `names`, the syntactic names named by the original names
#' @keywords internal
#' @noRd
modelbased_syntactic_model <- function(model, data, call = rlang::caller_env()) {
  if (is.null(data)) {
    return(NULL)
  }
  variables <- tryCatch(
    insight::find_variables(model, flatten = TRUE, verbose = FALSE),
    error = function(e) NULL
  )
  if (is.null(variables)) {
    variables <- colnames(data)
  }
  variables <- intersect(variables, colnames(data))
  bad <- variables[make.names(variables) != variables]
  if (length(bad) == 0) {
    return(NULL)
  }
  taken <- colnames(data)
  new_names <- character(0)
  for (b in bad) {
    candidate <- make.names(b)
    while (candidate %in% c(taken, new_names)) {
      candidate <- paste0(candidate, "_")
    }
    new_names <- c(new_names, candidate)
  }
  names(new_names) <- bad
  fail <- function(reason = NULL) {
    cli::cli_warn(c(
      "Variable names that are not syntactic ({.val {bad}}) can make standard errors, tests, and confidence intervals wrong, and the model could not be refit with syntactic names.",
      "i" = "Rename the variables (e.g., {.code {make.names(bad[1])}}) and fit the model again.",
      if (!is.null(reason)) c("x" = reason)
    ), call = call)
    NULL
  }

  cl <- insight::get_call(model)
  if (is.null(cl) || !is.call(cl)) {
    return(fail())
  }
  env <- tryCatch(environment(stats::formula(model)), error = function(e) NULL)
  if (is.null(env)) {
    env <- globalenv()
  }
  rename_symbols <- function(e) {
    if (is.symbol(e) && as.character(e) %in% names(new_names)) {
      return(as.name(new_names[[as.character(e)]]))
    }
    if (is.call(e)) {
      return(as.call(lapply(as.list(e), rename_symbols)))
    }
    e
  }
  args <- as.list(cl)[-1]
  arg_names <- if (is.null(names(args))) rep("", length(args)) else names(args)
  for (i in seq_along(args)) {
    if (identical(arg_names[i], "data")) {
      next
    }
    a <- args[[i]]
    # A formula stored in an object (e.g., lm(f, data = d))
    if (is.symbol(a)) {
      value <- tryCatch(eval(a, env), error = function(e) NULL)
      if (inherits(value, "formula")) {
        a <- value
      }
    }
    if (inherits(a, "formula")) {
      f_env <- environment(a)
      a <- rename_symbols(a)
      a <- stats::as.formula(a, env = f_env)
    } else {
      a <- rename_symbols(a)
    }
    if (is.null(a)) {
      args[i] <- list(NULL)
    } else {
      args[[i]] <- a
    }
  }
  renamed_data <- data
  colnames(renamed_data)[match(bad, colnames(renamed_data))] <- new_names
  refit_env <- new.env(parent = env)
  assign(".apa7_data", renamed_data, envir = refit_env)
  args$data <- as.name(".apa7_data")
  new_call <- as.call(c(cl[[1]], args))
  refit <- tryCatch(eval(new_call, refit_env), error = function(e) e)
  if (inherits(refit, "error")) {
    return(fail(conditionMessage(refit)))
  }
  # The refit model must be the same model
  same <- tryCatch(
    isTRUE(all.equal(
      as.numeric(stats::logLik(model)),
      as.numeric(stats::logLik(refit)),
      tolerance = 1e-6
    )),
    error = function(e) {
      isTRUE(all.equal(
        unname(insight::get_parameters(model)$Estimate),
        unname(insight::get_parameters(refit)$Estimate),
        tolerance = 1e-6
      ))
    }
  )
  if (!same) {
    return(fail("The refit model differs from the original model."))
  }
  list(model = refit, names = new_names)
}

#' Variable names in specifications (e.g., `"x y=[sd]"`) replaced with
#' syntactic names
#' @param specs character vector of specifications, or other values (returned
#'   unchanged)
#' @param new_names syntactic names named by the original names
#' @keywords internal
#' @noRd
modelbased_rename_specs <- function(specs, new_names) {
  if (!is.character(specs)) {
    return(specs)
  }
  vapply(
    specs,
    \(s) {
      name <- trimws(sub("=.*$", "", s))
      if (!name %in% names(new_names)) {
        return(s)
      }
      rest <- if (grepl("=", s, fixed = TRUE)) sub("^[^=]*", "", s) else ""
      paste0(new_names[[name]], rest)
    },
    character(1),
    USE.NAMES = FALSE
  )
}

#' Specifications as strings
#'
#' Turns a named list or named vector (e.g., `list(x = "[sd]", g = NULL)` or
#' `list(x = c(1, 2))`) into strings (e.g., `"x=[sd]"` or `"x=c(1, 2)"`).
#' Unnamed elements are variable names. Other inputs are returned unchanged.
#' @keywords internal
#' @noRd
modelbased_spec_strings <- function(x) {
  if (!is.list(x) && is.null(names(x))) {
    return(x)
  }
  if (is.list(x) && is.null(names(x))) {
    return(unlist(x))
  }
  nms <- names(x)
  out <- character(0)
  for (i in seq_along(x)) {
    value <- x[[i]]
    name <- nms[i]
    if (is.na(name) || !nzchar(name)) {
      out <- c(out, as.character(value))
    } else if (is.null(value)) {
      out <- c(out, name)
    } else if (is.character(value) && length(value) == 1 && grepl("^\\[.*\\]$", value)) {
      out <- c(out, paste0(name, "=", value))
    } else if (is.numeric(value)) {
      out <- c(out, paste0(name, "=c(", paste(value, collapse = ", "), ")"))
    } else {
      out <- c(out, paste0(name, "=c(", paste0("'", as.character(value), "'", collapse = ", "), ")"))
    }
  }
  out
}

#' Variable names from a quoted or unquoted argument
#'
#' A name (e.g., `hp`) or a `c()` of names and strings (e.g.,
#' `c(am, "hp=[sd]")`) that are variables in the model's data become strings.
#' Anything else is evaluated (e.g., `"hp"`, or an object holding names).
#' @param q quosure of the argument
#' @param variables names of the variables in the model's data
#' @keywords internal
#' @noRd
modelbased_variable_names <- function(q, variables) {
  expr <- rlang::quo_get_expr(q)
  as_name <- function(e) {
    if (is.symbol(e) && as.character(e) %in% variables) {
      return(as.character(e))
    }
    if (is.character(e) && length(e) == 1) {
      return(e)
    }
    NULL
  }
  name <- as_name(expr)
  if (!is.null(name)) {
    return(name)
  }
  if (is.call(expr) && identical(expr[[1]], quote(c))) {
    parts <- lapply(as.list(expr)[-1], as_name)
    if (length(parts) > 0 && !any(vapply(parts, is.null, logical(1)))) {
      return(unlist(parts))
    }
  }
  tryCatch(
    rlang::eval_tidy(q),
    error = function(e) {
      unknown <- setdiff(all.vars(expr), variables)
      if (length(unknown) > 0 && length(variables) > 0) {
        cli::cli_abort(
          "{.val {unknown}} {?is/are} not {?a variable/variables} in the model's data.",
          call = NULL
        )
      }
      rlang::cnd_signal(e)
    }
  )
}

#' modelbased output, computed from a model if needed
#' @param fun name of the modelbased function (also its output class)
#' @keywords internal
#' @noRd
modelbased_estimates <- function(x, fun, ..., call = rlang::caller_env()) {
  if (inherits(x, fun)) {
    if (...length() > 0) {
      cli::cli_warn(
        "Arguments in {.arg ...} are ignored because {.arg fit} is already output of {.fn modelbased::{fun}}.",
        call = call
      )
    }
    return(x)
  }
  functions <- c(
    estimate_means = "apa_means",
    estimate_contrasts = "apa_contrasts",
    estimate_slopes = "apa_slopes"
  )
  other <- intersect(names(functions), class(x))
  if (length(other) > 0) {
    cli::cli_abort(
      "{.arg fit} is output of {.fn modelbased::{other[1]}}. Use {.fn {functions[[other[1]]]}} instead.",
      call = call
    )
  }
  if (is.data.frame(x)) {
    cli::cli_abort(
      "{.arg fit} must be a model or output of {.fn modelbased::{fun}}, not a plain data frame.",
      call = call
    )
  }
  rlang::check_installed(
    c("modelbased", "marginaleffects"),
    reason = "to estimate marginal means, contrasts, and slopes."
  )
  f <- getExportedValue("modelbased", fun)
  f(x, ...)
}

#' Set numeric variables named in by without values (e.g., "x") to their
#' mean and 1 SD above and below it ("x=[sd]")
#' @param factors numeric variables that the model treats as factors
#' @keywords internal
#' @noRd
modelbased_numeric_by <- function(data, by, factors = character(0)) {
  if (is.null(data) || !is.character(by)) {
    return(by)
  }
  continuous <- vapply(
    by,
    \(v) {
      v %in% colnames(data) &&
        !(v %in% factors) &&
        is.numeric(data[[v]]) &&
        length(unique(stats::na.omit(data[[v]]))) > 2
    },
    logical(1)
  )
  by[continuous] <- paste0(by[continuous], "=[sd]")
  by
}

#' Variables that the model's formula makes factors (e.g., `factor(cyl)`)
#' @keywords internal
#' @noRd
model_factors <- function(model) {
  terms <- tryCatch(insight::find_terms(model, flatten = TRUE), error = function(e) NULL)
  pattern <- "^(base::)?(as\\.)?(factor|ordered)\\("
  terms <- terms[grepl(pattern, terms)]
  unique(unlist(lapply(terms, \(term) {
    tryCatch(all.vars(str2lang(term)), error = function(e) NULL)
  })))
}

# Shortcut labels ----

#' Labels of moderator values set with a modelbased shortcut
#'
#' For example, `"x=[sd]"` gives "-1*SD* (12.23)", "*M* (14.23)", and
#' "+1*SD* (16.23)", and `"x=[fivenum]"` gives the minimum, quartiles,
#' median, and maximum.
#' @param v values of the variable
#' @param var name of the variable
#' @param by the `by` attribute of the modelbased output
#' @returns labels, or `NULL` if no shortcut was used
#' @keywords internal
#' @noRd
modelbased_shortcut_labels <- function(v, var, by) {
  if (!is.numeric(v)) {
    return(NULL)
  }
  shortcut <- modelbased_shortcut(var, by)
  names <- modelbased_shortcut_names(shortcut)
  values <- sort(unique(v))
  if (is.null(names) || length(values) != length(names)) {
    return(NULL)
  }
  labels <- paste0(names[match(v, values)], " (", modelbased_values(v), ")")
  attr(labels, "shortcut") <- shortcut
  labels
}

#' Shortcut (e.g., "sd") used for a variable in by or contrast specifications
#' (e.g., "x=[sd]"), or NULL
#' @keywords internal
#' @noRd
modelbased_shortcut <- function(var, specs) {
  # Specifications are "x=[sd]", or "x = c('[sd]')" when by is a list (e.g.,
  # list(x = "[sd]"))
  specs <- gsub("\\s", "", as.character(specs))
  pattern <- "^(.+)=(c\\()?['\"]?\\[([A-Za-z0-9]+)\\]['\"]?\\)?$"
  matched <- grepl(pattern, specs) & sub(pattern, "\\1", specs) == var
  if (sum(matched) != 1) {
    return(NULL)
  }
  sub(pattern, "\\3", specs[matched])
}

#' Names of the values a shortcut gives, from lowest to highest
#' @keywords internal
#' @noRd
modelbased_shortcut_names <- function(shortcut) {
  if (is.null(shortcut)) {
    return(NULL)
  }
  minus <- "\u2212"
  switch(
    shortcut,
    sd = ,
    meansd = c(paste0(minus, "1*SD*"), "*M*", "+1*SD*"),
    mad = c(paste0(minus, "1*MAD*"), "*Mdn*", "+1*MAD*"),
    fivenum = c("Min", "*Q*~1~", "*Mdn*", "*Q*~3~", "Max"),
    quartiles = c("*Q*~1~", "*Mdn*", "*Q*~3~"),
    minmax = c("Min", "Max"),
    NULL
  )
}

#' Definitions of the symbols in shortcut labels
#' @keywords internal
#' @noRd
modelbased_shortcut_abbreviations <- function(shortcuts) {
  defs <- character(0)
  if ("mad" %in% shortcuts) {
    defs <- c(defs, "*MAD*" = "median absolute deviation")
  }
  if ("quartiles" %in% shortcuts) {
    defs <- c(defs, "*Q*~1~" = "first quartile", "*Q*~3~" = "third quartile")
  } else if ("fivenum" %in% shortcuts) {
    # fivenum() gives Tukey's hinges, which can differ slightly from quartiles
    defs <- c(
      defs,
      "*Q*~1~" = "first quartile (lower hinge)",
      "*Q*~3~" = "third quartile (upper hinge)"
    )
  }
  defs
}

# Formatting modelbased tables ----

#' Format numeric levels (e.g., moderator values) for row labels
#' @keywords internal
#' @noRd
modelbased_values <- function(v) {
  if (is.numeric(v)) {
    whole <- all(abs(v - round(v)) < 1e-8, na.rm = TRUE)
    return(signs::signs(v, accuracy = if (whole) 1 else 0.01, big.mark = ","))
  }
  as.character(v)
}

#' Are slopes estimated at values of the predictor itself?
#'
#' @param trend name of the predictor
#' @param by the `by` argument (e.g., `"x = c(1, 5)"`)
#' @param focal the variables of the rows
#' @returns `TRUE` or `FALSE`
#' @keywords internal
#' @noRd
trend_in_by <- function(trend, by, focal) {
  if (length(trend) == 0 || length(by) == 0) {
    return(FALSE)
  }
  by <- if (is.list(by)) names(by) else trimws(sub("[=[].*$", "", as.character(by)))
  all(trend %in% focal) && any(trend %in% by)
}

#' Do contrasts compare slopes?
#'
#' modelbased compares the slopes of a numeric variable in `contrast` that has
#' no values, across the levels of the variables in `by`.
#' @param d data frame of modelbased contrasts
#' @param a its attributes
#' @returns `TRUE` or `FALSE`
#' @keywords internal
#' @noRd
is_slope_contrast <- function(d, a) {
  if (length(a$contrast) != 1 || length(a$by) == 0 || grepl("=", a$contrast, fixed = TRUE)) {
    return(FALSE)
  }
  if (!identical(a$backend, "emmeans")) {
    return(identical(a$coef_name, "Slope"))
  }
  # With its emmeans backend, modelbased does not say
  values <- tryCatch(insight::get_data(a[["model"]], verbose = FALSE)[[a$contrast]], error = function(e) NULL)
  is.numeric(values) && !all(c(as.character(d$Level1), as.character(d$Level2)) %in% as.character(values))
}

#' Estimates of each category of the outcome of an ordinal or multinomial model
#'
#' The category becomes a column with the name of the outcome, like the other
#' variables in the headings. modelbased also compares different categories
#' (e.g., the probability of "low" in one group and of "high" in another).
#' Those contrasts are left out, and the *p*-values are adjusted for the
#' others, as modelbased adjusts them: Tukey's method and the Sidak correction
#' under each heading, and other methods for all of them.
#' @param d data frame of modelbased output
#' @param a its attributes
#' @param kind `"means"`, `"contrasts"`, or `"slopes"`
#' @returns list with the changed `d` and the `name` of the outcome, or `NULL`
#'   for other models
#' @keywords internal
#' @noRd
modelbased_categories <- function(d, a, kind, call = rlang::caller_env()) {
  # (Not a predictor of that name)
  predictors <- sub("=.*$", "", c(a$focal_terms, a$by, a$contrast))
  columns <- setdiff(c("Response", "Response1", "Response2"), trimws(predictors))
  columns <- intersect(columns, colnames(d))
  info <- a$model_info %||% if (length(columns) > 0) {
    # (With its emmeans backend, modelbased does not give it)
    tryCatch(insight::model_info(a[["model"]], verbose = FALSE), error = function(e) NULL)
  }
  if (!has_outcome_categories(info)) {
    if (length(columns) > 0) {
      cli::cli_abort(c(
        "{.arg fit} is a model with several outcomes, and this table needs a model for each.",
        i = "Give a list of models (e.g., {.code list(lm(y1 ~ x), lm(y2 ~ x))})."
      ), call = call)
    }
    return(NULL)
  }
  stop_across <- \() cli::cli_abort(c(
    "This {.arg comparison} compares different categories of the outcome.",
    i = "For comparisons within each category, leave out {.arg comparison}, or use {.fn marginaleffects::avg_comparisons} and give its output to {.fn apa_contrasts}."
  ), call = call)
  if (length(columns) == 0) {
    stop_across()
  }
  name <- if (length(a$response) == 1) a$response else "Outcome"
  if ("Response" %in% columns) {
    d[[name]] <- as.character(d$Response)
  } else {
    categories <- unique(c(as.character(d$Response1), as.character(d$Response2)))
    d <- d[as.character(d$Response1) == as.character(d$Response2), , drop = FALSE]
    d[[name]] <- as.character(d$Response1)
    by <- intersect(a$focal_terms, colnames(d))
    contrasts <- split(mean_keys(d, c(by, "Level1", "Level2")), factor(d[[name]], levels = categories))
    if (!all(vapply(contrasts, \(x) length(x) > 0 && setequal(x, contrasts[[1]]), logical(1)))) {
      stop_across()
    }
    d <- readjust_contrasts(d, a$p_adjust, blocks = mean_keys(d, c(name, by)), call = call)
  }
  list(d = d[order(match(d[[name]], unique(d[[name]]))), , drop = FALSE], name = name)
}

#' Adjust the *p*-values of some of the contrasts that were computed
#' @param d data frame of modelbased contrasts
#' @param method how the *p*-values were adjusted
#' @param blocks the heading that each contrast is under
#' @returns `d` with *p*-values adjusted for its rows alone
#' @keywords internal
#' @noRd
readjust_contrasts <- function(d, method, blocks, call = rlang::caller_env()) {
  method <- method %||% "none"
  statistic <- d[[intersect(c("t", "z"), colnames(d))[1]]]
  if (method == "none" || is.null(d$p)) {
    return(d)
  }
  df <- d$df %||% rep(Inf, nrow(d))
  p <- 2 * stats::pt(-abs(statistic), df)
  size <- as.vector(table(blocks)[blocks])
  methods <- stats::p.adjust.methods
  if (tolower(method) %in% tolower(methods)) {
    d$p <- stats::p.adjust(p, methods[match(tolower(method), tolower(methods))])
  } else if (method == "tukey") {
    levels <- (1 + sqrt(1 + 8 * size)) / 2
    d$p <- stats::ptukey(sqrt(2) * abs(statistic), levels, df, lower.tail = FALSE)
  } else if (method == "sidak") {
    d$p <- -expm1(size * log1p(-p))
  } else {
    cli::cli_abort(c(
      "{.code p_adjust = \"{method}\"} is not available for models with outcome categories.",
      i = "Use another method (e.g., {.val holm})."
    ), call = call)
  }
  d
}

#' Header, LaTeX header, and definition of the estimate column
#' @keywords internal
#' @noRd
modelbased_estimate_header <- function(coef_name, kind) {
  switch(
    coef_name,
    Mean = if (kind == "means") {
      c(header = "*M*", latex = "$M$", abbreviation = "estimated marginal mean")
    } else {
      c(header = "*M*", latex = "$M$", abbreviation = NA)
    },
    Median = c(header = "*Mdn*", latex = "$Mdn$", abbreviation = "median"),
    "Risk ratio" = c(header = "*RR*", latex = "$RR$", abbreviation = "risk ratio"),
    "Odds ratio" = c(header = "*OR*", latex = "$OR$", abbreviation = "odds ratio"),
    c(header = coef_name, latex = coef_name, abbreviation = NA)
  )
}

#' Table of modelbased output
#' @param kind `"means"`, `"contrasts"`, or `"slopes"`
#' @keywords internal
#' @noRd
modelbased_table <- function(
  x,
  kind,
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  format_variable_names = TRUE,
  effect_size = FALSE,
  sd = NULL,
  johnson_neyman = FALSE,
  equivalence = NULL,
  equivalence_units = "raw",
  equivalence_level = NULL,
  letter_contrasts = NULL,
  letters_alpha = .05,
  call = rlang::caller_env()
) {
  d <- as.data.frame(x)
  a <- attributes(x)
  info <- a$model_info
  # What only emmeans output has, or NULL
  emm <- a$emmeans
  # What only marginaleffects output has, or NULL
  me <- a$apa7_marginaleffects
  if (
    isTRUE(info$is_bayesian) ||
      any(c("pd", "ROPE_Percentage", "BF") %in% colnames(d))
  ) {
    cli::cli_abort("Estimates from Bayesian models are not yet supported.", call = call)
  }

  # The outcome whose categories have estimates of their own, or NULL
  category <- me$category
  if (is.null(emm) && is.null(me)) {
    categories <- modelbased_categories(d, a, kind, call = call)
    if (!is.null(categories)) {
      d <- categories$d
      category <- categories$name
      a$focal_terms <- c(category, a$focal_terms)
    }
  }

  # Original names of variables that were renamed to refit the model
  original <- a$apa7_original_names
  label <- function(v) {
    if (!is.null(original) && length(v) > 0) {
      v <- ifelse(v %in% names(original), unname(original[v]), v)
    }
    # Labels (FMT-9) apply whether or not other names are formatted
    if (format_variable_names) {
      variable_name_formatter(v)
    } else {
      display_names(v, active_labels(), format = FALSE)
    }
  }

  coef_col <- intersect(
    c(a$coef_name, "Mean", "Probability", "Difference", "Slope", "Median", "Coefficient", "Ratio"),
    colnames(d)
  )[1]
  own_estimate <- !is.null(emm) || !is.null(me)
  if (own_estimate) {
    coef_col <- a$coef_name
  }
  if (is.na(coef_col)) {
    cli::cli_abort("Cannot find the estimates in {.arg fit}.", call = call) # nocov
  }
  estimates <- d[[if (own_estimate) "apa7_estimate" else coef_col]]
  # Contrasts of a numeric variable without values compare its slopes
  slope_contrast <- !own_estimate && kind == "contrasts" && is_slope_contrast(d, a)
  if (slope_contrast) {
    if (isTRUE(effect_size) || !is.null(sd) || (!is.null(equivalence) && equivalence_units == "sd")) {
      cli::cli_abort(c(
        "Cohen's {.emph d} cannot be computed from differences between slopes.",
        i = "To compare means, give the values of {.arg contrast} (e.g., {.code contrast = \"{a$contrast[1]}=[sd]\"})."
      ), call = call)
    }
    effect_size <- FALSE
  }
  means_transformation <- if (!own_estimate && kind == "means") modelbased_means_transformation(a, info)
  if (identical(means_transformation, "link") && is_probability_model(info)) {
    # Back-transformed from a link scale
    coef_col <- "Probability"
    a$predict <- "response"
  }
  # Differences and slopes that were transformed back (e.g., to ratios)
  transformation <- if (!own_estimate && kind != "means") {
    modelbased_transformation(a, info, kind, call = call)
  }
  if (!is.null(transformation)) {
    coef_col <- transformation$coef_name %||% coef_col
    if (kind == "contrasts" && !slope_contrast) {
      if (isTRUE(effect_size) || !is.null(sd) || (!is.null(equivalence) && equivalence_units == "sd")) {
        cli::cli_abort(c(
          "Cohen's {.emph d} cannot be computed from differences that were transformed.",
          i = "Leave out {.arg transform}."
        ), call = call)
      }
      effect_size <- FALSE
    }
  } else if (!own_estimate && kind == "contrasts" && coef_col == "Ratio") {
    # comparison = "ratio"
    transformation <- list(coef_name = "Ratio")
  }
  focal <- intersect(a$focal_terms, colnames(d))
  # Labels of a variable's levels, naming shortcut values (e.g., "+1*SD*")
  shortcuts <- character(0)
  contrast_values <- NULL
  # Names of the values without the values, and what the values are, for tables
  # of several outcomes (R/modelbased_outcomes.R)
  short_label <- NULL
  level_values <- list()
  keep_values <- function(var, labels) {
    pairs <- unique(data.frame(value = d[[var]], text = sub(" \\((.*)\\)$", " = \\1", labels)))
    level_values[[label(var)]] <<- pairs$text[order(pairs$value)]
    sub(" \\(.*\\)$", "", labels)
  }
  level_labels <- function(var) {
    labels <- modelbased_shortcut_labels(d[[var]], var, a$by)
    if (is.null(labels)) {
      return(modelbased_values(d[[var]]))
    }
    shortcuts <<- c(shortcuts, attr(labels, "shortcut"))
    short_label <<- keep_values(var, as.character(labels))
    as.character(labels)
  }
  trend <- a$trend
  # The predictor is in the rows, too, if its slope is estimated at several of
  # its own values (e.g., of a curve), and it is in `by`
  moderators <- if (is.null(me) && trend_in_by(trend, a$by, focal)) focal else setdiff(focal, trend)
  contrast_vars <- a$contrast

  if (!is.null(me)) {
    layout <- marginaleffects_layout(d, me, focal, label)
    row_label <- layout$row_label
    first_header <- layout$first_header
    heading_vars <- layout$heading_vars
    if (!isFALSE(johnson_neyman) && !is.null(johnson_neyman)) {
      cli::cli_abort(
        c(
          "Johnson-Neyman intervals are not computed for {.pkg marginaleffects} output.",
          i = "Use {.fn apa_slopes} with the model (e.g., {.code apa_slopes(fit, trend = \"x\", by = \"m\")})."
        ),
        call = call
      )
    }
    johnson_neyman <- FALSE
    # Cohen's d is for differences between levels, unless it is asked for
    if (is.null(effect_size) && is.null(sd) && !me$contrasts$levels) {
      effect_size <- FALSE
    }
  } else if (kind == "means") {
    if (length(focal) == 0) {
      cli::cli_abort("Cannot find the focal variables of the means in {.arg fit}.", call = call) # nocov
    }
    row_var <- focal[length(focal)]
    heading_vars <- focal[-length(focal)]
    row_label <- level_labels(row_var)
    first_header <- label(row_var)
  } else if (kind == "contrasts") {
    contrast_names <- trimws(sub("=.*$", "", contrast_vars))
    heading_vars <- setdiff(focal, contrast_names)
    # What is compared: the levels of `contrast`, or of `by` if the contrasts
    # are of slopes
    compared <- if (slope_contrast) a$by else contrast_vars
    compared_names <- trimws(sub("=.*$", "", compared))
    if (slope_contrast) {
      compared <- compared[!compared_names %in% heading_vars]
      compared_names <- setdiff(compared_names, heading_vars)
    }
    ratio <- coef_col %in% c("Odds ratio", "Ratio")
    contrast_labels <- if (!own_estimate && !all(c("Level1", "Level2") %in% colnames(d))) {
      # Contrasts that have names (e.g., "Linear", or "b1=b2")
      as.character(d[[intersect(c("Parameter", "Level"), colnames(d))[1]]])
    }
    named_contrasts <- !is.null(contrast_labels) &&
      !any(grepl("pairwise|reference|sequential", deparse1(a$comparison)))
    row_label <- if (!is.null(contrast_labels)) {
      if (named_contrasts) contrast_labels else gsub(" - ", " \u2212 ", contrast_labels, fixed = TRUE)
    } else if (is.null(emm$row_label)) {
      paste0(d$Level1, if (ratio) " / " else " \u2212 ", d$Level2)
    } else {
      emm$row_label
    }
    first_header <- if (length(compared) == 1 && !named_contrasts) label(compared_names) else "Contrast"
    # Values set with a shortcut (e.g., "x=[sd]") are named (e.g., "*M* \u2212 \u22121*SD*")
    if (length(compared) == 1 && is.null(contrast_labels)) {
      shortcut <- modelbased_shortcut(compared_names, compared)
      names <- modelbased_shortcut_names(shortcut)
      level1 <- suppressWarnings(as.numeric(as.character(d$Level1)))
      level2 <- suppressWarnings(as.numeric(as.character(d$Level2)))
      values <- sort(unique(c(level1, level2)))
      if (!is.null(names) && !anyNA(values) && length(values) == length(names)) {
        row_label <- paste0(names[match(level1, values)], if (ratio) " / " else " \u2212 ", names[match(level2, values)])
        shortcuts <- c(shortcuts, shortcut)
        contrast_values <- paste0(names, " = ", modelbased_values(values))
      }
    }
  } else {
    if (length(moderators) == 0) {
      heading_vars <- character(0)
      row_label <- rep(label(trend), nrow(d))
      first_header <- "Predictor"
    } else {
      row_var <- moderators[length(moderators)]
      heading_vars <- moderators[-length(moderators)]
      row_label <- level_labels(row_var)
      first_header <- label(row_var)
    }
  }

  # Unformatted columns, named as in apa_parameters()
  d_b <- tibble::tibble(Parameter = row_label, Estimate = estimates)
  if ("SE" %in% colnames(d) && !all(is.na(d$SE))) {
    d_b$SE <- d$SE
  }
  ci <- if (is.null(a$ci)) 0.95 else a$ci
  if (all(c("CI_low", "CI_high") %in% colnames(d))) {
    d_b$CI <- ci
    d_b$CI_low <- d$CI_low
    d_b$CI_high <- d$CI_high
  }
  stat <- character(0)
  if (kind != "means") {
    if ("t" %in% colnames(d)) {
      if ("df" %in% colnames(d) && all(is.infinite(d$df))) {
        # Asymptotic tests
        d_b$z <- d$t
        stat <- "z"
      } else {
        d_b$t <- d$t
        stat <- "t"
        if ("df" %in% colnames(d)) {
          d_b$df_error <- d$df
          stat <- c("t", "df_error")
        }
      }
    } else if ("z" %in% colnames(d)) {
      d_b$z <- d$z
      stat <- "z"
    }
    if ("p" %in% colnames(d)) {
      d_b$p <- d$p
    }
  }
  # Probabilities and differences between them are bounded
  probability <- (isTRUE(info$is_binomial) || isTRUE(info$is_bernoulli) || !is.null(category)) &&
    !identical(a$predict, "link") &&
    kind != "slopes" &&
    !slope_contrast &&
    !isTRUE(me$unbounded)
  # (Unless they were transformed to other units)
  bounded_values <- probability && !isTRUE(transformation$other) && !identical(means_transformation, "other")
  es <- NULL
  equivalence_note <- NULL
  if (!is.null(equivalence)) {
    read_ci <- ci
    ci <- equivalence_level
    in_sd <- equivalence_units == "sd"
    if (in_sd) {
      # The standard deviation that Cohen's d uses
      es <- contrast_effect_sizes(
        d,
        model = a[["model"]],
        info = info,
        probability = probability,
        sd = sd,
        ci = ci,
        required = TRUE,
        call = call
      )
    } else if (is.null(effect_size) && is.null(sd)) {
      effect_size <- FALSE
    }
    added <- add_contrast_equivalence(
      d_b,
      d,
      equivalence,
      units = equivalence_units,
      coef_name = coef_col,
      probability = bounded_values,
      ci = ci,
      read_ci = read_ci,
      me = me,
      scale = attr(es, "sd"),
      adjusted = !is.null(a$p_adjust) && !identical(a$p_adjust, "none"),
      header = (column_formats %||% the$column_formats)$p_equivalence@header,
      call = call
    )
    d_b <- added$d_b
    equivalence_note <- added$note
    if (in_sd) {
      es$CI_low <- d_b$CI_low / attr(es, "sd")
      es$CI_high <- d_b$CI_high / attr(es, "sd")
      equivalence_note$estimated_sd <- identical(attr(es, "source"), "sigma")
    }
    if (!is.null(emm)) emm$ci_adjust <- "none"
    if (!is.null(me)) me["ci_adjust"] <- list(NULL)
  }
  predictor_parameters <- c(
    "Parameter",
    "Estimate",
    intersect("SE", colnames(d_b)),
    if ("CI_low" %in% colnames(d_b)) "CI",
    stat,
    intersect(c("p", "p_equivalence"), colnames(d_b))
  )

  # Column formats
  cf <- if (is.null(column_formats)) the$column_formats else column_formats
  estimate_header <- modelbased_estimate_header(coef_col, kind)
  if (is.null(cf$Estimate)) {
    est <- cf$M
    est@name <- "Estimate"
    est@header <- estimate_header[["header"]]
    est@latex <- estimate_header[["latex"]]
    abbreviation <- estimate_header[["abbreviation"]]
    if (!is.null(me) && coef_col == "Mean") {
      abbreviation <- "predicted mean"
    }
    est@abbreviation <- if (is.na(abbreviation)) character(0) else abbreviation
    cf$Estimate <- est
  }
  cf$Parameter@formatter <- \(x, ...) x
  # Probabilities and differences between them have no leading zero
  if (bounded_values) {
    bounded <- \(x, accuracy = the$accuracy, ...) {
      align_chr(x, accuracy = accuracy, trim_leading_zeros = TRUE, format_integers = TRUE)
    }
    cf$Estimate@formatter <- bounded
    if (!is.null(cf$SE)) {
      se <- cf$SE
      se@formatter <- bounded
      cf$SE <- se
    }
    cf <- es_ci_format(cf)
  }

  tbl <- format_apa_parameters(
    d_b,
    predictor_parameters = predictor_parameters,
    starred = starred,
    bolded = bolded,
    column_formats = cf,
    t_with_df = TRUE,
    text = list(kind = "estimates")
  )
  record <- attr(tbl, "apa_note", exact = TRUE)
  text <- attr(tbl, "apa7_text", exact = TRUE)

  # Letters that mark which means differ. The values for apa_text() do not
  # have them.
  marks <- NULL
  if (!is.null(letter_contrasts)) {
    marks <- mean_letters(d, estimates, letter_contrasts, row_var, heading_vars, alpha = letters_alpha, call = call)
    tbl[[cf$Estimate@header]] <- add_mean_letters(tbl[[cf$Estimate@header]], marks)
  }

  # Standardized differences (Cohen's d)
  if (is.null(es) && kind == "contrasts" && !isFALSE(effect_size)) {
    es <- contrast_effect_sizes(
      d,
      # Not a$model, which would match model_info when there is no model
      model = a[["model"]],
      info = info,
      probability = probability,
      sd = sd,
      ci = ci,
      required = isTRUE(effect_size)
    )
  }
  if (!is.null(es)) {
    added <- add_contrast_effect_sizes(tbl, text, record, es, ci)
    tbl <- added$tbl
    text <- added$text
    record <- added$record
  }

  # Which standard errors were asked for
  se <- modelbased_se(a, info)

  # Johnson-Neyman regions of significance for a single numeric moderator
  jn <- NULL
  if (kind == "slopes" && !isFALSE(johnson_neyman)) {
    # (The regions are of a line, so not for slopes at values of the predictor)
    moderator <- if (any(trend %in% moderators)) character(0) else setdiff(moderators, category)
    if (length(moderator) == 1 && is.numeric(d[[moderator]])) {
      # Without the covariance matrix of the table's standard errors, the
      # regions would not agree with its tests
      jn_vcov <- if (!is.null(se$vcov)) modelbased_varcov(a[["model"]], se$vcov)
      jn <- if (is.null(se$vcov) || !is.null(jn_vcov)) {
        johnson_neyman(
          a[["model"]],
          trend,
          moderator,
          ci = ci,
          vcov = jn_vcov,
          required = isTRUE(johnson_neyman),
          call = rlang::caller_env()
        )
      } else if (isTRUE(johnson_neyman)) {
        cli::cli_abort(
          "Johnson-Neyman intervals could not be computed from the covariance matrix in {.arg vcov}.",
          call = rlang::caller_env()
        )
      }
      if (!is.null(jn)) {
        jn$trend <- label(trend)
        jn$moderator <- label(moderator)
      }
    } else if (isTRUE(johnson_neyman)) {
      cli::cli_abort("Johnson-Neyman intervals need exactly one numeric moderator in {.arg by}, and not the predictor itself.", call = rlang::caller_env())
    }
  }

  # Heading rows for the other variables in by
  key <- NULL
  outcome_key <- NULL
  short_key <- NULL
  ord <- seq_len(nrow(tbl))
  if (length(heading_vars) > 0) {
    short_keys <- list()
    keys <- purrr::map(heading_vars, \(v) {
      shortcut <- modelbased_shortcut_labels(d[[v]], v, a$by)
      if (!is.null(shortcut)) {
        shortcuts <<- c(shortcuts, attr(shortcut, "shortcut"))
        short_keys[[v]] <<- paste0(label(v), ": ", keep_values(v, as.character(shortcut)))
        return(paste0(label(v), ": ", as.character(shortcut)))
      }
      if (v %in% category) {
        # (Tables of several outcomes name the outcome already)
        short_keys[[v]] <<- d[[v]]
        return(paste0(label(v), ": ", d[[v]]))
      }
      sep <- if (is.numeric(d[[v]])) " = " else ": "
      short_keys[[v]] <<- paste0(label(v), sep, modelbased_values(d[[v]]))
      short_keys[[v]]
    })
    short_keys <- unname(short_keys)
    key <- if (is.null(emm)) {
      do.call(paste, c(keys, sep = ", "))
    } else {
      emmeans_heading_keys(keys, d[heading_vars])
    }
    short_key <- if (is.null(emm)) {
      do.call(paste, c(short_keys, sep = ", "))
    } else {
      emmeans_heading_keys(short_keys, d[heading_vars])
    }
    outcome_key <- if (any(category %in% heading_vars)) {
      keys[[match(category, heading_vars)]] <- d[[category]]
      do.call(paste, c(keys, sep = ", "))
    } else {
      key
    }
    text$heading <- text_clean(key)
    ord <- order(match(key, unique(key)))
    key <- key[ord]
    outcome_key <- outcome_key[ord]
    short_key <- short_key[ord]
    tbl <- add_heading_rows(tbl[ord, , drop = FALSE], key)
  }
  colnames(tbl)[1] <- first_header

  # Predictors held constant
  model <- a[["model"]]
  adjusted <- setdiff(stats::na.omit(a$adjusted_for), c(trend, focal))
  if (isTRUE(info$is_mixed) && !is.null(model)) {
    random <- tryCatch(
      insight::find_random(model, flatten = TRUE),
      error = function(e) NULL
    )
    adjusted <- setdiff(adjusted, random)
  }
  grid <- a$datagrid
  held <- character(0)
  held_values <- character(0)
  averaged <- character(0)
  for (v in adjusted) {
    values <- if (!is.null(grid) && v %in% colnames(grid)) unique(grid[[v]]) else NULL
    if (is.numeric(values) && length(values) == 1) {
      held <- c(held, label(v))
      held_values <- c(held_values, align_chr(values, accuracy = the$accuracy))
    } else {
      averaged <- c(averaged, label(v))
    }
  }

  record$table <- "modelbased"
  if (!is.null(me)) {
    groups <- setdiff(focal, me$category)
    me$focal <- if (length(groups) > 0) label(groups)
    me$category <- if (!is.null(me$category)) label(me$category)
    me$n <- nrow(d)
    me$variables <- if (length(me$variables) > 0) label(me$variables)
    me$compared <- if (length(me$rows$compared) > 0) label(me$rows$compared)
    me$cases$counterfactual <- if (length(me$cases$counterfactual) > 0) label(me$cases$counterfactual)
    me$terms <- if (length(me$contrasts$terms) > 0) label(me$contrasts$terms)
    me$held <- stats::setNames(
      vapply(me$held, modelbased_values, character(1)),
      label(names(me$held))
    )
    me$clusters <- if (inherits(me$vcov, "formula")) label(all.vars(me$vcov))
    # Not the matrix or function itself
    me$vcov <- if (is.character(me$vcov) || is.logical(me$vcov) || is.null(me$vcov)) me$vcov else 0
    record$marginaleffects <- me
    record$probability_outcome <- is_probability_model(info) &&
      !identical(a$predict, "link")
  }
  record$abbreviations <- combine_abbreviations(
    record$abbreviations,
    modelbased_shortcut_abbreviations(shortcuts)
  )
  record$kind <- kind
  response <- modelbased_response(a, transformation, other = identical(means_transformation, "other"))
  record$response <- if (is.null(response)) NULL else label(response)
  record$coef_name <- coef_col
  # (The note of marginaleffects output has a sentence of its own)
  if (is.null(me)) {
    record$vcov <- modelbased_se_sentence(se, label)
  }
  record$transformation <- transformation
  record$means_transformation <- means_transformation
  record$category <- !is.null(category)
  record$estimate <- a$estimate
  record$held <- held
  record$held_values <- held_values
  record$probability <- probability
  record$averaged <- averaged
  record$link <- if (is.null(info$link_function)) "identity" else info$link_function
  record$predict <- a$predict
  record$p_adjust <- if ("p" %in% colnames(d)) a$p_adjust else attr(letter_contrasts, "p_adjust")
  record$letters <- if (!is.null(letter_contrasts)) {
    list(within = if (length(heading_vars) > 0) label(heading_vars), alpha = letters_alpha)
  }
  if (kind == "contrasts" && !own_estimate && !is.null(record$p_adjust) && !identical(record$p_adjust, "none")) {
    record$ci_adjust <- if (is.null(equivalence)) contrast_ci_adjustment(d, coef_col, ci, record$p_adjust) else "none"
  }
  # The number of cases (NOTE-6), unless the note says how many were averaged.
  # emmeans output does not have the model.
  clustered <- isTRUE(info$is_mixed)
  counted <- !is.null(me) && me$averaged && identical(me$cases$kind, "sample") && !is.null(me$cases$n)
  record$n <- if (!is.null(model) && (clustered || !counted)) {
    tryCatch(model_n_sentence(model, label), error = function(e) NULL)
  }
  record$trend <- if (is.null(trend)) NULL else label(trend)
  record$moderators <- if (kind == "slopes") label(setdiff(moderators, category)) else NULL
  record$trend_values <- if (kind == "slopes" && is.null(me)) any(trend %in% moderators)
  record$contrast_vars <- if (kind == "contrasts" && is.null(me)) label(compared_names) else NULL
  if (kind == "contrasts" && !own_estimate) {
    record$named_contrasts <- named_contrasts
    record$slopes_of <- if (slope_contrast) label(contrast_names)
  }
  record$contrast_values <- contrast_values
  record$johnson_neyman <- jn
  if (!is.null(emm)) {
    record$emmeans <- emm[c("pairwise", "ci_adjust", "cross_adjust", "regrid")]
    record$emmeans$by <- if (length(emm$by) > 0) label(emm$by)
    record$emmeans$covariates <- stats::setNames(emm$covariates, label(names(emm$covariates)))
  }
  record$effect_size <- if (!is.null(es)) {
    list(
      sd = attr(es, "sd"),
      source = attr(es, "source"),
      ci = ci,
      # Its interval is that of the equivalence test
      test_ci = !is.null(equivalence) && equivalence_units == "sd"
    )
  }
  record$equivalence <- equivalence_note

  attr(tbl, "apa_note") <- record
  attr(tbl, "no_format_columns") <- first_header
  text$n_rows <- nrow(tbl)
  attr(tbl, "apa7_text") <- text
  # What a table of several outcomes needs (R/modelbased_outcomes.R)
  if (isTRUE(the$modelbased_keep_raw)) {
    attr(tbl, "apa7_modelbased_raw") <- list(
      d_b = d_b[ord, ],
      es = es[ord, ],
      ci = ci,
      heading = outcome_key,
      label = row_label[ord],
      short_label = (short_label %||% row_label)[ord],
      short_heading = short_key,
      level_values = level_values[intersect(label(focal), names(level_values))],
      letters = marks[ord],
      column_formats = cf,
      predictor_parameters = predictor_parameters,
      probability = probability,
      # (The rows of an average slope of each category)
      first_header = if (is.null(category) || category %in% heading_vars) first_header else "Category",
      response = response,
      shortcut_abbreviations = modelbased_shortcut_abbreviations(shortcuts)
    )
  }
  as_apa7_tbl(labels_formatted(tbl))
}

#' Add Cohen's *d* and its interval to a table of contrasts
#' @param tbl,text,record the table, its record for apa_text(), and its note
#'   record
#' @param es output of contrast_effect_sizes()
#' @returns list of the changed `tbl`, `text`, and `record`
#' @keywords internal
#' @noRd
add_contrast_effect_sizes <- function(tbl, text, record, es, ci) {
  d_header <- "*d*"
  d_ci_header <- paste0(round(ci * 100, 2), "% CI for *d*")
  tbl[[d_header]] <- align_chr(es$d, accuracy = the$accuracy)
  tbl[[d_ci_header]] <- ci_md(
    align_chr(es$CI_low, accuracy = the$accuracy),
    align_chr(es$CI_high, accuracy = the$accuracy)
  )
  # (In a list, some models may have no d)
  none <- is.na(es$d)
  tbl[none, c(d_header, d_ci_header)] <- NA_character_
  text <- text_effect_size(text, tbl[[d_header]], tbl[[d_ci_header]], ci, d_header, "d")
  # After the CI of the difference (before the test statistic)
  before <- grep("CI$", colnames(tbl), value = TRUE)[1]
  if (!is.na(before)) {
    tbl <- dplyr::relocate(tbl, dplyr::all_of(c(d_header, d_ci_header)), .after = dplyr::all_of(before))
  }
  record$headers <- c(record$headers, stats::setNames(c(d_header, d_ci_header), c("d", "d_CI")))
  list(tbl = tbl, text = text, record = record)
}

#' Put rows under headings
#' @param tbl formatted table
#' @param key heading of each row. Rows with the same heading are together.
#' @keywords internal
#' @noRd
add_heading_rows <- function(tbl, key) {
  tbl <- dplyr::mutate(tbl, dplyr::across(dplyr::everything(), as.character))
  pieces <- purrr::map(unique(key), \(k) {
    block <- tbl[key == k, , drop = FALSE]
    block[[1]] <- paste0("\u2003", block[[1]])
    heading <- tbl[0, , drop = FALSE]
    heading[1, 1] <- k
    dplyr::bind_rows(heading, block)
  })
  dplyr::mutate(
    dplyr::bind_rows(pieces),
    dplyr::across(dplyr::everything(), \(v) ifelse(is.na(v), "", v))
  )
}

#' How the confidence intervals of modelbased contrasts were adjusted
#'
#' modelbased does not say: with its marginaleffects backend the intervals are
#' not adjusted, and with its emmeans backend they are, by the Bonferroni
#' method when the *p*-values have a method without intervals (e.g., Holm's).
#' The intervals themselves show it: their half-widths divided by the standard
#' errors are the critical values.
#' @param d data frame of contrasts
#' @param estimate name of the estimate column
#' @param ci confidence level
#' @param p_adjust adjustment of the *p*-values
#' @returns `"none"`, `"bonferroni"`, `"same"` (as the *p*-values), or `NULL`
#'   when the intervals do not show it (e.g., back-transformed intervals)
#' @keywords internal
#' @noRd
contrast_ci_adjustment <- function(d, estimate, ci, p_adjust) {
  if (!all(c(estimate, "SE", "CI_low", "CI_high") %in% colnames(d)) || length(ci) != 1) {
    return(NULL)
  }
  df <- d[[intersect(c("df", "df_error"), colnames(d))[1]]]
  if (is.null(df)) {
    df <- rep(Inf, nrow(d))
  }
  below <- (d[[estimate]] - d$CI_low) / d$SE
  above <- (d$CI_high - d[[estimate]]) / d$SE
  if (anyNA(c(below, above, df)) || !isTRUE(all.equal(below, above, tolerance = 1e-4))) {
    return(NULL)
  }
  if (isTRUE(all.equal(above, stats::qt((1 + ci) / 2, df), tolerance = 1e-4))) {
    return("none")
  }
  # The number of comparisons that a Bonferroni correction would imply
  k <- (1 - ci) / (2 * stats::pt(-above, df))
  if (p_adjust == "bonferroni") {
    return("same")
  }
  if (all(k > 1.5) && isTRUE(all.equal(k, round(k), tolerance = 1e-4))) {
    return("bonferroni")
  }
  if (p_adjust %in% c("tukey", "sidak", "scheffe", "mvt", "dunnettx")) "same"
}

# Note sentences ----

#' Names of p-value adjustment methods
#' @keywords internal
#' @noRd
p_adjust_names <- function() c(
  holm = paste0("Holm's method ", cite("holmSimpleSequentiallyRejective1979")),
  bonferroni = "the Bonferroni correction",
  tukey = paste0("Tukey's method ", cite(c("kramerExtensionMultipleRange1956", "tukeyProblemMultipleComparisons1994"))),
  hochberg = "Hochberg's method",
  hommel = "Hommel's method",
  BH = paste0("the Benjamini\u2013Hochberg false discovery rate correction ", cite("benjaminiControllingFalseDiscovery1995")),
  fdr = paste0("the Benjamini\u2013Hochberg false discovery rate correction ", cite("benjaminiControllingFalseDiscovery1995")),
  BY = "the Benjamini\u2013Yekutieli correction",
  sidak = "the \u0160id\u00e1k correction",
  scheffe = "Scheff\u00e9's method",
  mvt = "the multivariate *t* method",
  dunnettx = "an approximation of Dunnett's method",
  esarey = "Esarey and Sumner's method"
)

#' Name of one method, as written in notes
#' @keywords internal
#' @noRd
p_adjust_name <- function(method) {
  names_written <- p_adjust_names()
  if (method %in% names(names_written)) names_written[[method]] else paste0("the ", method, " method")
}

#' @keywords internal
#' @noRd
modelbased_note_sentences <- function(record) {
  if (!is.null(record$marginaleffects)) {
    return(marginaleffects_note_sentences(record))
  }
  sentences <- character(0)
  of <- if (is.null(record$response)) "" else paste0(" of ", record$response)
  probability <- isTRUE(record$probability)
  estimates <- if (probability) "estimated probabilities" else "estimated marginal means"
  if (isTRUE(record$category)) {
    of <- paste0(" of each category of ", record$response %||% "the outcome")
  }

  # What the values are
  transformed <- transformed_estimates_sentence(record, estimates, of)
  sentences <- c(
    sentences,
    if (!is.null(transformed)) transformed else switch(
      record$kind,
      means = paste0("Values are ", estimates, of, "."),
      contrasts = if (!is.null(record$slopes_of) || isTRUE(record$named_contrasts)) {
        modelbased_contrast_sentence(record, estimates, of)
      } else if (is.null(record$emmeans)) {
        paste0(
          "Values are differences between ", estimates, of,
          " (the first level minus the second)."
        )
      } else {
        emmeans_contrast_sentence(record, estimates, of)
      },
      slopes = paste0(
        if (length(record$moderators) > 0) {
          "Values are simple slopes of "
        } else if (isTRUE(record$category)) {
          "Values are average slopes of "
        } else {
          "The estimate is the average slope of "
        },
        record$trend,
        slope_definition(record, record$trend, of),
        if (length(record$moderators) > 0) paste0(" at each value of ", and_list(record$moderators)),
        "."
      )
    )
  )

  # Values of a contrasted variable set with a shortcut
  if (length(record$contrast_values) > 0) {
    sentences <- c(
      sentences,
      paste0(
        "The values of ", record$contrast_vars, " are ",
        and_list(record$contrast_values), "."
      )
    )
  }

  # Values that the rows of several outcomes only name
  for (variable in names(record$level_values)) {
    sentences <- c(
      sentences,
      paste0("The values of ", variable, " are ", and_list(record$level_values[[variable]]), ".")
    )
  }

  # Other predictors
  held <- record$held
  averaged <- record$averaged
  if (identical(record$estimate, "average")) {
    sentences <- c(
      sentences,
      "Estimates are averages of the predictions for the observed values of the other predictors."
    )
  } else if (identical(record$estimate, "population")) {
    sentences <- c(
      sentences,
      "Estimates are averages of counterfactual predictions for all observations in the sample."
    )
  } else if (length(held) > 0 || length(averaged) > 0) {
    parts <- c(
      if (length(held) > 0) {
        paste0(
          and_list(held),
          if (length(held) == 1) " is held at its mean (" else " are held at their means (",
          and_list(record$held_values),
          ")"
        )
      },
      if (length(averaged) > 0) {
        paste0("estimates are averaged over the levels of ", and_list(averaged))
      }
    )
    sentence <- paste(parts, collapse = ", and ")
    sentences <- c(
      sentences,
      paste0(toupper(substring(sentence, 1, 1)), substring(sentence, 2), ".")
    )
  }

  sentences <- c(sentences, emmeans_covariate_sentence(record$emmeans$covariates))

  # Means that were transformed, and differences and slopes in other units
  on_link <- !identical(record$link, "identity") && identical(record$predict, "link")
  if (isTRUE(record$transformation$other) || (identical(record$means_transformation, "other") && !on_link)) {
    sentences <- c(sentences, "Values were transformed after they were estimated.")
  }

  # Scale of estimates from models with a link function
  if (identical(record$means_transformation, "link") || (identical(record$means_transformation, "other") && on_link)) {
    link <- link_name(record$link)
    sentences <- c(
      sentences,
      if (record$means_transformation == "link") {
        paste0("Estimates are on the response scale (computed on the ", link, " scale and then back-transformed).")
      } else {
        paste0("Estimates were computed on the ", link, " scale and then transformed.")
      }
    )
  } else if (!is.null(transformed)) {
    ratio <- if (record$kind == "contrasts") "A ratio of 1 means no difference." else "A ratio of 1 means no change."
    scale <- record$transformation$scale
    sentences <- c(
      sentences,
      if (record$coef_name %in% c("Odds ratio", "Ratio")) ratio,
      if (!is.null(scale)) paste0("The tests were done on the ", scale, " scale.")
    )
  } else if (record$coef_name %in% c("Odds ratio", "Ratio")) {
    scale <- if (record$coef_name == "Ratio") link_name(record$link) else "log odds ratio"
    sentences <- c(
      sentences,
      paste0(
        "Ratios and their confidence intervals are back-transformed from the ",
        scale, " scale, on which the tests were done."
      )
    )
  } else if (isTRUE(record$emmeans$regrid)) {
    sentences <- c(sentences, "Estimates are on the response scale.")
  } else if (!identical(record$link, "identity")) {
    link <- link_name(record$link)
    what <- switch(record$kind, means = "Estimates", contrasts = "Differences", slopes = "Slopes")
    # Whether predictions are averaged (over observations or factor levels),
    # which makes the order of back-transforming and averaging matter
    averaged_obs <- isTRUE(record$estimate %in% c("average", "population"))
    averages <- averaged_obs || length(averaged) > 0
    if (identical(record$predict, "link")) {
      sentences <- c(sentences, paste0(what, " are on the ", link, " scale."))
    } else if (identical(record$predict, "response") && averages && is.null(record$emmeans)) {
      # modelbased >= 0.19 default for estimate = "average" or "population"
      sentences <- c(
        sentences,
        paste0(
          what, " are on the response scale (each prediction was back-transformed from the ",
          link, " scale before averaging)."
        )
      )
    } else if (isTRUE(record$predict %in% c("invlink(link)", "inverse_link")) && averaged_obs) {
      sentences <- c(
        sentences,
        paste0(
          what, " are on the response scale (predictions were averaged on the ",
          link, " scale and then back-transformed)."
        )
      )
    } else {
      sentences <- c(
        sentences,
        paste0(what, " are on the response scale (back-transformed from the ", link, " scale).")
      )
    }
  }

  # Johnson-Neyman regions of significance
  sentences <- c(sentences, johnson_neyman_sentence(record$johnson_neyman))

  # Standardized differences
  es <- record$effect_size
  sentences <- c(sentences, effect_size_sentence(es))

  # Letters that mark which means differ
  sentences <- c(sentences, mean_letters_sentence(record))

  # p-value adjustment
  if (!is.null(record$emmeans)) {
    sentences <- c(sentences, emmeans_adjustment_sentence(record))
  } else if (!is.null(record$p_adjust)) {
    adj <- record$p_adjust
    if (identical(adj, "none")) {
      if (record$kind == "contrasts" || !is.null(record$letters)) {
        sentences <- c(sentences, "*p*-values are not adjusted for multiple comparisons.")
      }
    } else {
      method <- p_adjust_name(adj)
      sentences <- c(
        sentences,
        paste0(
          "*p*-values are adjusted for multiple comparisons ",
          if (isTRUE(record$within_outcome)) "within each outcome ",
          "with ", method, "."
        ),
        switch(
          if (is.null(record$ci_adjust)) "unknown" else record$ci_adjust,
          none = "Confidence intervals are not adjusted.",
          bonferroni = "Confidence intervals are adjusted with the Bonferroni correction.",
          same = "Confidence intervals are adjusted with the same method."
        ),
        if (isTRUE(record$ci_adjust %in% c("bonferroni", "same")) && length(es) > 0) {
          "Confidence intervals for *d* are not adjusted."
        }
      )
    }
  }

  # Abbreviations and probability notes
  c(sentences, parameters_note_sentences(record))
}

#' What a slope is, in parentheses
#' @param trend label of the predictor
#' @param of " of " and the response, or ""
#' @keywords internal
#' @noRd
slope_definition <- function(record, trend, of) {
  in_outcome <- sub("^ of", if (isTRUE(record$category)) " in the probability of" else " in", of)
  if (isTRUE(record$trend_values)) {
    # The slope of a curve changes within a unit
    paste0(" (the rate of change", in_outcome, " per unit of ", trend, ")")
  } else {
    paste0(" (the expected change", in_outcome, " for a one-unit increase in ", trend, ")")
  }
}

#' What contrasts of slopes, and contrasts that have names, are
#' @inheritParams transformed_estimates_sentence
#' @keywords internal
#' @noRd
modelbased_contrast_sentence <- function(record, estimates, of) {
  named <- isTRUE(record$named_contrasts)
  ratio <- record$coef_name == "Ratio"
  # Slopes of the logarithm of the outcome are ratios when exponentiated
  exponentiated <- record$coef_name %in% c("Ratio", "Odds ratio") && !is.null(record$transformation$scale)
  what <- if (exponentiated) {
    "exponentiated contrasts"
  } else if (named) {
    "contrasts"
  } else if (ratio) {
    "ratios"
  } else {
    "differences"
  }
  if (is.null(record$slopes_of)) {
    return(paste0("Values are ", what, " of ", estimates, of, "."))
  }
  paste0(
    "Values are ",
    if (exponentiated && !named) "exponentiated differences between" else if (what == "differences") "differences between" else paste(what, "of"),
    " slopes of ", record$slopes_of,
    if (exponentiated) "" else slope_definition(record, record$slopes_of, of),
    " across levels of ", and_list(record$contrast_vars),
    if (!named) paste0(" (the first level ", if (ratio && !exponentiated) "divided by" else "minus", " the second)"),
    "."
  )
}

#' What differences or slopes are after they were transformed
#' @param record note record
#' @param estimates what is compared (e.g., "estimated marginal means")
#' @param of " of " and the response, or ""
#' @returns `NULL` when they are still differences or slopes
#' @keywords internal
#' @noRd
transformed_estimates_sentence <- function(record, estimates, of) {
  transformation <- record$transformation
  if (is.null(transformation$coef_name)) {
    return(NULL)
  }
  odds <- record$coef_name == "Odds ratio"
  ratio <- odds || record$coef_name == "Ratio"
  if (ratio && (!is.null(record$slopes_of) || isTRUE(record$named_contrasts))) {
    return(modelbased_contrast_sentence(record, estimates, of))
  }
  if (record$kind == "contrasts") {
    return(if (odds) {
      paste0(
        "Values are odds ratios", sub("^ of", " for", of),
        " (the odds at the first level divided by the odds at the second)."
      )
    } else if (ratio) {
      paste0(
        "Values are ratios of ", if (!is.null(transformation$scale)) "back-transformed ",
        estimates, of, " (the first level divided by the second)."
      )
    } else {
      paste0(
        "Values are transformed differences between ", estimates, of,
        " (the first level minus the second)."
      )
    })
  }
  several <- length(record$moderators) > 0
  at <- if (several) paste0(" at each value of ", and_list(record$moderators))
  if (!ratio) {
    return(paste0(
      if (several) "Values are transformed simple slopes of " else "The estimate is the transformed average slope of ",
      record$trend, at, "."
    ))
  }
  outcome <- if (is.null(record$response)) "the outcome" else record$response
  paste0(
    if (several) "Values are ratios" else "The estimate is a ratio",
    " (", if (!several) "on average, ", "the factor by which ",
    if (odds) paste("the odds of", outcome, "are") else paste(outcome, "is"),
    " multiplied for a one-unit increase in ", record$trend, ")", at, "."
  )
}

#' Note sentence that defines Cohen's *d* of the differences
#' @param es list with the standard deviation (`sd`) and its `source`, or `NULL`
#' @keywords internal
#' @noRd
effect_size_sentence <- function(es) {
  if (length(es) == 0) {
    return(NULL)
  }
  sd_text <- trimws(align_chr(es$sd, accuracy = the$accuracy))
  mark_note_kind("abbreviations", if (identical(es$source, "sigma")) {
    paste0(
      "*d* = difference divided by the residual standard deviation of the model (",
      sd_text,
      if (isTRUE(es$test_ci)) ")." else "); its confidence interval accounts for the uncertainty in the residual standard deviation."
    )
  } else {
    paste0("*d* = difference divided by ", sd_text, ".")
  })
}

# Effect sizes of contrasts ----

#' Cohen's d for contrasts
#'
#' Each difference is divided by the model's residual standard deviation (or
#' `sd`). The standard error of d accounts for the uncertainty of the
#' residual SD: \eqn{SE_d^2 = (SE/\sigma)^2 + d^2 / (2 df)}, as in
#' `emmeans::eff_size()`.
#' @param d data frame of modelbased contrasts
#' @param model the model, or NULL
#' @param info modelbased model information
#' @param probability whether the contrasts are differences in probabilities
#' @param sd standardizer given by the user, or NULL
#' @param ci confidence level
#' @param required if TRUE, an error is given when d cannot be computed
#' @returns tibble with d, CI_low, and CI_high (with attributes sd and source),
#'   or NULL
#' @keywords internal
#' @noRd
contrast_effect_sizes <- function(
  d,
  model,
  info,
  probability,
  sd = NULL,
  ci = getOption("apa7.ci", .95),
  required = FALSE,
  call = rlang::caller_env(2)
) {
  force(call)
  fail <- function(...) {
    if (required) {
      cli::cli_abort(c(...), call = call)
    }
    NULL
  }
  if (!("Difference" %in% colnames(d))) {
    return(fail("Effect sizes need differences between means."))
  }
  link <- if (is.null(info$link_function)) "identity" else info$link_function
  if (probability || !identical(link, "identity")) {
    return(fail(
      "Cohen's {.emph d} is computed only for models of continuous outcomes with an identity link (e.g., {.fn lm} or {.fn aov}).",
      i = "For logistic and other generalized linear models, differences are not on a standardized scale."
    ))
  }
  source <- "user"
  df <- if ("df" %in% colnames(d) && all(is.finite(d$df))) d$df else NULL
  if (is.null(sd)) {
    if (isTRUE(info$is_mixed)) {
      return(fail(
        "For mixed models, give the standard deviation to standardize the differences with {.arg sd}.",
        i = "For example, the square root of the sum of the variance components and the residual variance, or the residual {.emph SD} for within-cluster differences."
      ))
    }
    sigma <- if (is.null(model)) NULL else tryCatch(insight::get_sigma(model, ci = NULL, verbose = FALSE), error = function(e) NULL)
    sigma <- suppressWarnings(as.numeric(sigma))
    if (length(sigma) != 1 || is.na(sigma) || sigma <= 0) {
      return(fail(
        "Cohen's {.emph d} needs the model's residual standard deviation, which could not be found.",
        i = "Give the standard deviation with {.arg sd}."
      ))
    }
    sd <- sigma
    source <- "sigma"
    sigma_df <- tryCatch(insight::get_df(model, type = "residual"), error = function(e) NULL)
    if (length(sigma_df) == 1 && is.finite(sigma_df)) {
      df <- rep(sigma_df, nrow(d))
    }
  }
  es <- d$Difference / sd
  se <- if ("SE" %in% colnames(d)) d$SE / sd else rep(NA_real_, nrow(d))
  # The standardizer's uncertainty, when it was estimated from the model
  if (source == "sigma" && !is.null(df)) {
    se <- sqrt(se^2 + es^2 / (2 * df))
  }
  crit <- if (is.null(df)) stats::qnorm(1 - (1 - ci) / 2) else stats::qt(1 - (1 - ci) / 2, df)
  out <- tibble::tibble(d = es, CI_low = es - crit * se, CI_high = es + crit * se)
  attr(out, "sd") <- sd
  attr(out, "source") <- source
  out
}

#' Stop for models pooled after multiple imputation, which modelbased cannot
#' use, but emmeans and marginaleffects can
#' @param fun name of the modelbased function
#' @keywords internal
#' @noRd
stop_modelbased_pooled <- function(x, fun, call = rlang::caller_env()) {
  if (!inherits(x, c("mira", "mipo", "mids"))) {
    return(invisible(x))
  }
  code <- switch(
    fun,
    estimate_means = "apa_means(emmeans::emmeans(fit, ~ group))",
    estimate_contrasts = "apa_contrasts(pairs(emmeans::emmeans(fit, ~ group)))",
    "apa_slopes(marginaleffects::avg_slopes(fit, variables = \"x\"))"
  )
  cli::cli_abort(
    c(
      "{.pkg modelbased} cannot make this table from models of imputed data sets.",
      i = "{if (fun == \"estimate_slopes\") \"marginaleffects\" else \"emmeans\"} pools the estimates of {.fn with} models: {.code {code}}"
    ),
    call = call
  )
}
