## Submission

This is an update of apa7 from 0.3.0 to 0.4.0. It adds APA-style tables for
cluster profiles (`apa_clusters()`), more hypothesis tests in `apa_htest()`
(one-way analyses of variance, Kruskal-Wallis, Friedman, Fisher's exact,
and McNemar's tests, Bayes factor tests, and tables that stack different
kinds of tests), and support for more models: Bayesian regression
('rstanarm' and 'brms'), causal mediation and its sensitivity analysis
('mediation'), generalized least squares ('nlme'), survey-weighted models
('survey'), instrumental-variable and fixed-effects models ('ivreg' and
'fixest'), models pooled after multiple imputation ('mice'), linear models
with robust standard errors ('estimatr'), Tobit models ('AER', 'censReg',
and 'VGAM'), and ANOVA tables of 'afex' mixed models. See NEWS.md for
details, including the changes that can affect existing tables.

## Test environments

* Local: Windows 11, R 4.6.2 (`R CMD check --as-cran`): no errors, warnings,
  or notes (with version 0.3.0.9000, the only note was the development
  version number)
* GitHub Actions: macOS (R-release), Windows (R-release), and Ubuntu
  (R-release and R-oldrel-1)
* win-builder: R-release and R-devel: OK (no errors, warnings, or notes)
* R-hub: Linux (Ubuntu, R-devel), macOS arm64 (R-devel), and Windows
  (R-devel): passed

## R CMD check results

0 errors | 0 warnings | 0 notes

* New packages in Suggests ('AER', 'BayesFactor', 'brms', 'censReg',
  'estimatr', 'fixest', 'ivreg', 'loo', 'mediation', 'mice', 'mitml',
  'rstanarm', 'survey', 'VGAM') are used conditionally: examples check
  `requireNamespace()` and tests call `skip_if_not_installed()`.
* 'bayestestR' is new in Imports, and 'snakecase' was removed.

## Reverse dependencies

There are no reverse dependencies on CRAN.
