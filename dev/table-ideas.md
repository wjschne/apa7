# Table ideas from APA journals

Log of tables in published articles that could improve apa7 (see "Monitor some APA journals" in `dev/priorities.md`). Tables are described, not copied, because most are copyrighted. An idea moves to `dev/priorities.md` when it recurs across articles and the maintainer agrees with it.

## Trial: *Journal of Personality and Social Psychology* (2026-12-25, draft)

### Sample and its limits

13 articles published from January 2023 to September 2026: every one found in Europe PMC for that period whose full text NCBI's text-mining service returned (one more was not retrieved, because of the service's rate limit).

- **Not a random sample.** Only two are formally open access (McGeehan, Bracegirdle). The other 11 are author manuscripts in PubMed Central that may be used for text mining, which favors funded, longitudinal, and health research. By their DOIs, 10 are from the personality section, 3 from the interpersonal section, and none from the attitudes section, so there are few experiments and no ANOVA tables.
- **Text only.** Tables were read as extracted text, long ones as excerpts, and near-identical tables in a series were skipped. Bold, color, and rules are known only when a note mentions them. The published layout can differ from the manuscript's.
- "apa7 now" was tried with the committed version (a2fad02) where it says "tried". The rest is from the help pages.

### Ideas, by how often they appeared

| Idea | Articles | apa7 now | Suggestion |
|---|---|---|---|
| **1. Same predictors, several outcomes side by side** | 5: Dugan, Ringwald, Willroth, Charles, Newman | Tried: `apa_parameters()` and `apa_performance_comparison()` stop for lists of `lm` models with different outcomes, and `apa_parameters()` also for `glm`, with an error about "the same data". `performance_parameters = NA` avoids it in `apa_parameters()`. `mlm` models work (`outcomes = "columns"`). Lists of `lmer` models work, without a test of the change. | Leave out changes and tests when the outcomes differ, say so in the note, and still show each model's own fit, as lists of different kinds of models already do (TAB-7) |
| **2. Correlations between two sets of variables** (predictors in rows, outcomes in columns) | 3: Ma, Ringwald, Luo | Tried: `apa_cor()` stops and says they are not supported | Support them, with an option for *r* [CI] in one cell or in separate columns |
| **3. One row per model**, with only the key terms (e.g., one row per measure, with age, gender, and their interaction in columns) | 3: Luo, Weidmann, Newman | No function found | A way to choose terms and turn a list of models into one row each. Design it with idea 1 |
| **4. Separate columns for *M*, *SD*, range, and reliability**, under a spanner for each wave or sample | 2: Lee, Charles | Tried: `apa_descriptives()` puts *M* (*SD*) in one cell and the range in a row below | A layout with one column per statistic |
| **5. Within- and between-person variance, ICC, or multilevel reliability** of daily measures | 2: Lee, Newman | No function found | Descriptives for clustered data |
| **6. Several meta-analyses in one table** (one per trait or outcome) | 2: McGeehan, Willroth | Tried: `apa_publication_bias()` takes one meta-analysis, and `apa_parameters()` stacks a list of them | Lists in `apa_publication_bias()` and `apa_subgroups()` |

Seen in one article only, so not proposed yet:

- Reliabilities on the diagonal of a correlation matrix, correlations below it, and pairwise *n* above it (Weidmann)
- Fit of several sets of models under headings, with the best model in each set in bold (Ringwald)
- A dagger on estimates that are no longer significant after covariates are added (Dugan)

### Already covered, or outside apa7

- **Bold for significance** (5 articles: Ma, McGeehan, Ringwald, Willroth, Weidmann): covered by `bolded` in `apa_parameters()` and `bold_significant` in `apa_cor()`.
- **Study descriptions, measures, and hypotheses in words** (8 articles): written by hand; `apa_flextable()` can style them.
- **Symbols that summarize many results** (e.g., +, −, or a check mark; 3 articles: Dugan, Luo, Willroth): each article used its own system.

### Problems in apa7 found while testing

- [ ] `apa_cor(summary_functions = "Range")` stops ("must be size 1, not 2"), although the help lists `Range`.
- [ ] `apa_performance()` of a list of two meta-analyses with different numbers of studies makes a *Q* column for each *df*, and puts the second after *I*^2^.
- [ ] The note of `apa_parameters()` for such a list defines *&chi;*^2^ and stars that the table does not have, and gives the number of studies of only one meta-analysis.

### Articles

Table labels are those of the extracted text and can differ from the published numbers.

| First author | Published online | DOI | Tables of interest |
|---|---|---|---|
| Ma | 2026-09-03 | [10.1037/pspp0000614](https://doi.org/10.1037/pspp0000614) | T2: family factors by narcissism composites, *r* [CI] and *p*. T3: *r* with two partial *r*s in parentheses. T4: associations by birthplace group |
| Yoneda | 2026-06-15 | [10.1037/pspp0000606](https://doi.org/10.1037/pspp0000606) | T1 and T2: questions and results in words |
| McGeehan | 2025-12-08 | [10.1037/pspp0000577](https://doi.org/10.1037/pspp0000577) | T3: Egger's test per trait. T4: moderators by trait, with LL and UL columns. T5: estimates and *HR* [CI] |
| Dugan | 2025-10-27 | [10.1037/pspi0000502](https://doi.org/10.1037/pspi0000502) | T1: sample characteristics. T3: 24-variable correlation matrix. T6–T12: anxiety and avoidance side by side. T13: symbol summary |
| Ringwald | 2025-09-18 | [10.1037/pspp0000576](https://doi.org/10.1037/pspp0000576) | T1: *&beta;* only, traits by traits. T2: correlations across ages, in blocks. T3: growth-model fit, in blocks |
| Lee | 2025-07-14 | [10.1037/pspp0000568](https://doi.org/10.1037/pspp0000568) | T5: within- and between-person reliability. T6–T8: *M*, *SD*, min, and max for two samples side by side |
| Luo | 2023-11-01 | [10.1037/pspp0000485](https://doi.org/10.1037/pspp0000485) | T1: traits by health outcomes, *r* [CI]. T2: a row per trait with linear and quadratic age moderation. T3: symbol summary |
| Bracegirdle | 2023-06-19 | [10.1037/pspi0000426](https://doi.org/10.1037/pspi0000426) | Table 1: cross-lagged effects, 99% CI in LL and UL columns. Table 2: two network models side by side |
| Willroth | 2023-06-19 | [10.1037/pspp0000465](https://doi.org/10.1037/pspp0000465) | T2: *M* (*SD*) / *N* by sample. T4: *OR*s under four sets of covariates. T5: moderators for three outcomes side by side |
| Weidmann | 2023-06-01 | [10.1037/pspp0000463](https://doi.org/10.1037/pspp0000463) | T2: correlation matrix with reliabilities and *n*. T3: loadings. T6: a row per measure, *&beta;* of each term in columns |
| Charles | 2023-02-27 | [10.1037/pspp0000453](https://doi.org/10.1037/pspp0000453) | T1: *M*, *SD*, range, and *&omega;* by wave. T2–T4: multilevel models of three recall periods side by side |
| Prinzing | 2023-02-13 | [10.1037/pspi0000418](https://doi.org/10.1037/pspi0000418) | T1: summary of the studies |
| Newman | 2023-01-09 | [10.1037/pspp0000454](https://doi.org/10.1037/pspp0000454) | T6: within and between variance, ICC, and reliability. T7: a row per predictor, each from its own model, for four outcomes. T8: lagged effects in both directions |

## Trial: *Psychological Assessment* (2026-12-25, draft)

### Sample and its limits

11 articles published from December 2024 to July 2026: every one of the 55 found in Europe PMC (June 2024 to December 2026) whose full text NCBI's text-mining service returned. The limits of the *JPSP* trial apply here too (text only, long tables as excerpts), and:

- Only one is formally open access (Sewerynek). The others are author manuscripts, mostly clinical, and several are about ecological momentary assessment.
- **The journal's main topic is underrepresented.** Nine of the 55 titles name measurement invariance, but only two of those had text to read (Schick, Ali). No exploratory factor analysis was in the sample.
- "Tried" means with the committed version (eb0fa38).

### Ideas

| Idea | Articles | apa7 now | Suggestion |
|---|---|---|---|
| **7. Factor loadings by group side by side**, with items under a heading for each factor | 1: Ali (all three tables) | Tried: `apa_loadings()` stops for multiple-group lavaan models and for lists. `apa_parameters()` shows the groups side by side, but as paths (V → X1) with *SE* and *p* | Support multiple-group models in `apa_loadings()`. One article, but central to invariance studies |
| **4. Separate columns for *M*, *SD*, range, and other statistics** (again) | 2: Shono, Kleiman | As before. `apa_cor()` can show them if given functions (tried with minimum, maximum, skewness, and kurtosis), but only beside a correlation matrix and not by group | As before; add reliability as an optional column (Shono) |
| **2. Correlations between two sets of variables** (again) | 2: Shono, Edershile (each cell has *r* and *&beta;*, with and without zeros) | As before | As before |
| **1. Several outcomes side by side** (again) | 1: Kleiman | As before | As before |
| **5. Within- and between-person statistics** (again) | 1: Edershile (*&omega;*, and separate tables of associations) | As before | As before |
| **8. Several sequences of model comparisons under headings** | 1: Schick (invariance by race, sex, and time, for two versions of a scale); also Ringwald in *JPSP* | `apa_performance_comparison()` makes one sequence per table | A heading for each sequence |
| **9. Both triangles of a correlation matrix used** | 1: Shono (one test below the diagonal, another above); also Weidmann in *JPSP* | No option found in `apa_cor()` | An option for the upper triangle |

Seen in one article only: response options of rating items in columns, *n* (%) in each cell (Piccirillo; tried: `apa_descriptives()` puts them in rows), and sample characteristics by two groupings side by side (Schick; tried: `by` takes one variable).

### Already covered

- **Invariance tests** (Schick): tried, and `apa_performance_comparison()` gives the change in *&chi;*^2^, CFI, and RMSEA by default. The article also had columns for the comparison model and the decision.
- **Loading matrices** (Schick): `apa_loadings()`.
- **Sample characteristics by group** (5 articles: Edershile, Kleiman, Mohamed, Schick, Shono): `apa_descriptives()`, with tests if wanted.

No new problems in apa7 were found.

### Articles

| First author | Published online | DOI | Tables of interest |
|---|---|---|---|
| Victor | 2026-07-20 | [10.1037/pas0001491](https://doi.org/10.1037/pas0001491) | T1: a row per item, with *r*, *t*(*df*), *p*, and *d* [CI] |
| Edershile | 2026-07-20 | [10.1037/pas0001489](https://doi.org/10.1037/pas0001489) | T2: three sets of items side by side, with *&omega;*. T3 and T4: *r* and *&beta;* in each cell, within and between persons |
| Schick | 2026-07-09 | [10.1037/pas0001486](https://doi.org/10.1037/pas0001486) | T1: characteristics by race and by sex. T2 and T3: loadings. T4: invariance tests |
| Dmitrieva | 2026-05-07 | [10.1037/pas0001471](https://doi.org/10.1037/pas0001471) | T1: item wording |
| Mohamed | 2026-03-05 | [10.1037/pas0001449](https://doi.org/10.1037/pas0001449) | T1: characteristics by group |
| Ali | 2026-01-08 | [10.1037/pas0001453](https://doi.org/10.1037/pas0001453) | T1–T3: loadings overall and by group |
| Petersen | 2025-12-04 | [10.1037/pas0001441](https://doi.org/10.1037/pas0001441) | T1: correlations with eight summary rows below. T2: Bayesian model with Lower and Upper columns. T3: two outcomes under headings |
| Piccirillo | 2025-11-01 | [10.1037/pas0001381](https://doi.org/10.1037/pas0001381) | T2: response options in columns. T3: *n* (%) and *M* (*SD*), range |
| Sewerynek | 2025-05-15 | [10.1037/pas0001390](https://doi.org/10.1037/pas0001390) | T1: definitions |
| Kleiman | 2025-04-07 | [10.1037/pas0001371](https://doi.org/10.1037/pas0001371) | T2: *M*, *SD*, and range by group, then omnibus and post hoc tests. T3: mixed models of two outcomes side by side |
| Shono | 2024-12-01 | [10.1037/pas0001350](https://doi.org/10.1037/pas0001350) | T2: descriptives and reliabilities in columns. T3: both triangles used. T4: scores by criterion measures |

## Trial: *Journal of Applied Psychology* (2026-12-25, draft)

### Sample and its limits

9 articles published from September 2015 to July 2026. Europe PMC had only 12 articles of this journal for 2015 to 2026 (8 since 2020), so the search went further back than in the other trials. NCBI's text-mining service had text for 9; it had none for two (French, Newton), and one was not retrieved, because of the service's rate limit (Grant). The limits of the *JPSP* trial apply here too (text only, long tables as excerpts), and:

- **This is a weak picture of the journal.** The sample is small, partly old, and mostly funded health and work-family research. It has no meta-analyses, and few of the multilevel and team studies for which the journal is known. Reading articles by hand matters more here than for the other two journals.
- Only one is formally open access (Ballard). The others are author manuscripts.
- "Tried" means with the committed version (eb0fa38).

### Ideas

| Idea | Articles | apa7 now | Suggestion |
|---|---|---|---|
| **10. Reliabilities on the diagonal of a correlation matrix** | 5: Allen, Haynes, Wanberg, Froidevaux, Bamberger; also Weidmann in *JPSP* | No option found in `apa_cor()`, which shows a dash | An argument with the reliabilities, named by variable (e.g., from `apa_reliability()`), and a note that says what the diagonal shows. Variables without one keep the dash |
| **1. Several outcomes side by side** (again) | 5: Kossek, Haynes, Wanberg, Froidevaux, Hammer | As before for lists of models. Three of these are path or latent change models (Haynes, Wanberg, Froidevaux). Tried: `apa_parameters()` gives a lavaan model one row per path (ACT ← Education) | As before, and for lavaan models a layout with predictors in rows and outcomes in columns |
| **5. Within- and between-person (or group) statistics** (again) | 2: Haynes (an ICC column in the correlation matrix), Hammer (variance components and ICCs at three levels) | As before | As before |
| **11. Indirect effects, with a mediator in each column**, then the direct and total effects | 1: Wanberg. Froidevaux has a row per indirect path | Tried: defined parameters of lavaan models are rows, as in Froidevaux | Wait for more examples |
| **12. Estimate and *SE* in one cell**, e.g., .06 (.01) | 2: Haynes, Wanberg; also Charles in *JPSP* | Not tried | A way to combine columns, which would also serve *r* [CI] (idea 2) |
| **2. Correlations between two sets of variables** (again) | 1: Allen | As before | As before |
| **4. Separate columns for statistics** (again) | 1: Haynes (*N*, *M*, *SD*, and percentiles) | As before | As before |
| **8. Sequences of model comparisons under headings** (again) | 1: Anderson | As before | As before |
| **9. Both triangles of a correlation matrix used** (again) | 1: Anderson (twins below and partners above; offspring and parents) | As before | As before |

### Already covered

- **Correlation matrix with *M* and *SD*** (6 articles: Allen, Bamberger, Froidevaux, Hammer, Kossek, Wanberg): the default of `apa_cor()`. Several had 20 or more variables; Hammer split the matrix into two parts.
- **Logistic models side by side with *B*, *SE*, and *OR*** (Bamberger): tried, and `apa_parameters()` makes it, with other fit statistics (Tjur's *R*^2^ and *AIC*, not Nagelkerke's *R*^2^ and -2 log likelihood).

No new problems in apa7 were found.

### Articles

| First author | Published online | DOI | Tables of interest |
|---|---|---|---|
| Kossek | 2026-07-20 | [10.1037/apl0001395](https://doi.org/10.1037/apl0001395) | T2: correlations of 28 variables, significant ones in bold. T3: seven outcomes side by side, at two times. T4: moderators of the same outcomes |
| Allen | 2022-08-29 | [10.1037/apl0001032](https://doi.org/10.1037/apl0001032) | T7: &alpha; on the diagonal. T8 and T9: correlations with validation measures. T10: *AIC* of three models in columns |
| Anderson | 2022-01-27 | [10.1037/apl0001005](https://doi.org/10.1037/apl0001005) | T1: descriptives of four samples. T2 and T3: both triangles used. T4: *r* [CI]. T5: model comparisons under headings |
| Haynes | 2021-12-23 | [10.1037/apl0000977](https://doi.org/10.1037/apl0000977) | T1: percentiles in columns. T3: ICC(1) and composite reliabilities with correlations. T6–T8: outcomes side by side, *B* (*SE*) / *&beta;* in each cell |
| Wanberg | 2020-10-22 | [10.1037/apl0000831](https://doi.org/10.1037/apl0000831) | T2: &alpha; on the diagonal. T4 and T6: path models, *B* (*SE*) by outcome. T5 and T7: indirect effects by mediator |
| Froidevaux | 2020-02-27 | [10.1037/apl0000487](https://doi.org/10.1037/apl0000487) | T1: &alpha; on the diagonal. T2: path model by outcome. T3: indirect effects |
| Bamberger | 2017-08-24 | [10.1037/apl0000244](https://doi.org/10.1037/apl0000244) | T1: &alpha; on the diagonal. T2: four logistic models side by side |
| Ballard | 2016-03-10 | [10.1037/apl0000082](https://doi.org/10.1037/apl0000082) | Table 1: one regression |
| Hammer | 2015-09-07 | [10.1037/apl0000047](https://doi.org/10.1037/apl0000047) | T1: variance components and ICCs. T2: means by condition and time. T5–T7: mixed models by outcome |

## Trial: *Journal of Educational Psychology* (2026-12-25, draft)

### Sample and its limits

15 articles published from November 2020 to August 2025. Europe PMC had 37 articles of this journal for 2020 to 2026; the 32 newest were tried, and NCBI's text-mining service had text for 15. The limits of the *JPSP* trial apply here too (text only, long tables as excerpts), and:

- None of the 5 articles from 2026 had text, so the newest work is missing.
- Only two are formally open access (O'Reilly, Montero-Marin). The others are author manuscripts, mostly of funded research on reading, writing, and mathematics in the United States. Two pairs share a first author (Geary, Kim).
- "Tried" means with the committed version eb0fa38.

### Ideas

| Idea | Articles | apa7 now | Suggestion |
|---|---|---|---|
| **4. Separate columns for *M*, *SD*, range, and other statistics** (again) | 7: O'Reilly, Cole, Geary (2023), Kim (both), Silver, Holmes. Often with skewness and kurtosis, and with a spanner for each group or sample | As before | As before. The most common idea in this journal |
| **12. Estimate and *SE* in one cell** (again) | 6: Geary (both), Kim (Expanding), Silver, Holmes, Montero-Marin. Spencer has the estimate with its CI | No argument found in `apa_parameters()` | A way to combine columns. It makes room for several models or outcomes (idea 1) |
| **8. Sequences of model comparisons under headings** (again) | 3: Geary (2023), Kim (both) | As before. Both Kim articles also compare models with a chosen model and not the previous one; `apa_performance_comparison()` compares each with the one before (no argument found) | A heading for each sequence, and a choice of the model to compare with |
| **11. Direct, indirect, and total effects in columns** (idea 11, broader) | 3: Kim (Expanding), Spencer, Montero-Marin (a row per mediator and outcome, with the *a*, *b*, and direct paths in columns) | As before: a row for each effect | Now 4 of 48 articles, each with its own layout. Decide on one layout before writing code |
| **13. The same model in several groups** | 2: Holmes (age groups side by side), Geary (2023; girls and boys under headings); also Haynes in *JAP* | Tried: lists of `lm` or `glm` models of different groups stop with the "same data" error of idea 1. `performance_parameters = NA` avoids it for `lm`, without fit statistics. Multiple-group lavaan models already show the groups side by side | The same fix as idea 1 |
| **9. Both triangles of a correlation matrix used** (again) | 2: Kim (Crosslinguistic; two school programs), Edwards (zero-order and age-corrected) | As before | As before |
| **1. Several outcomes side by side** (again) | 1: Kim (Expanding). Five others put the outcomes under headings in one table: O'Reilly, Connor, Spencer, Siegelman, Holmes | As before | As before, with outcomes under headings as a second layout |
| **5. Within- and between-person (or group) statistics** (again) | 1: Montero-Marin (an ICC column) | As before | As before |

Nobody put reliabilities on the diagonal of a correlation matrix (idea 10), so that seems to be a custom of applied psychology.

### Already covered

- **Two groups compared on many measures, with *M*, *SD*, *t*, *p*, and *d*** (Geary, both; Holmes): tried, and `apa_htest()` makes it, with a CI for *d*. O'Reilly and Montero-Marin have effects from models that allow for schools, which is a different table.
- **Characteristics of the sample by group** (Hirshberg, Edwards, Montero-Marin): `apa_descriptives()`.
- **Fit of a sequence of structural equation models** (Geary, 2022): `apa_performance_comparison()`, tried with lavaan models.

No new problems in apa7 were found, other than the error with groups (idea 13), which has the same cause as idea 1.

### Articles

| First author | Published online | DOI | Tables of interest |
|---|---|---|---|
| O'Reilly | 2025-08-28 | [10.1037/edu0000973](https://doi.org/10.1037/edu0000973) | T3: descriptives of three samples, with median and range. T4: *M* (*SD*) by group with *g* [CI]. T6 and others: outcomes under headings |
| Cole | 2023-06-01 | [10.1037/edu0000806](https://doi.org/10.1037/edu0000806) | T1: two groups with *d*, ranges, skewness, and kurtosis. T3: fit by subgroup |
| Geary | 2023-05-11 | [10.1037/edu0000793](https://doi.org/10.1037/edu0000793) | T2: sex differences. T3: two sequences of models. T4 and T5: unstandardized and standardized estimates, each with (*SE*) |
| Connor | 2022-09-08 | [10.1037/edu0000758](https://doi.org/10.1037/edu0000758) | T6–T14: multilevel models with random effects below, some outcomes under headings |
| Geary | 2022-06-23 | [10.1037/edu0000763](https://doi.org/10.1037/edu0000763) | T2: sex differences. T3: sequence of models. T4 and T5: estimate (*SE*) |
| Hirshberg | 2022-03-17 | [10.1037/edu0000739](https://doi.org/10.1037/edu0000739) | T1: sample by group. The only results table in the text |
| Fyfe | 2021-10-21 | [10.1037/edu0000715](https://doi.org/10.1037/edu0000715) | T2: *M* (*SD*) by condition. T3: raw and partial correlations under headings |
| Kim | 2021-10-21 | [10.1037/edu0000516](https://doi.org/10.1037/edu0000516) | Crosslinguistic. T2: descriptives by program. T3: a program in each triangle. T4: structural and invariance models |
| Montero-Marin | 2021-10-18 | [10.1037/edu0000542](https://doi.org/10.1037/edu0000542) | T3: groups by time with ICC, *d*, and *B* [CI]. T4: mediation, a row per outcome |
| Kim | 2021-10-11 | [10.1037/edu0000564](https://doi.org/10.1037/edu0000564) | Expanding. T1: skewness and kurtosis. T5: models by outcome. T6: direct, indirect, and total effects by outcome |
| Edwards | 2021-10-07 | [10.1037/edu0000696](https://doi.org/10.1037/edu0000696) | T2: zero-order and age-corrected correlations. T4: four logistic models side by side |
| Siegelman | 2021-09-23 | [10.1037/edu0000672](https://doi.org/10.1037/edu0000672) | T2 and T3: outcomes under headings, with &Delta;*R*^2^ for blocks of predictors |
| Spencer | 2021-08-12 | [10.1037/edu0000670](https://doi.org/10.1037/edu0000670) | T1: total, direct, and indirect effects with CIs |
| Silver | 2021-07-29 | [10.1037/edu0000679](https://doi.org/10.1037/edu0000679) | T1: descriptives. T3: *M*, *SD*, and range below the correlations. T4 and T7: *B* (*SE*) and *&beta;* of two models |
| Holmes | 2020-11-12 | [10.1037/edu0000644](https://doi.org/10.1037/edu0000644) | T3, T5, and T7: descriptives by group. T4: age groups side by side, outcomes under headings. T6 and T8: path models by group |

## Second trial: *Journal of Applied Psychology* (2026-12-25, draft)

### Sample and its limits

21 articles supplied by the maintainer as PDFs of the published version: 12 published online from August to December 2026, and 9 in the issue of November 2026 (online from July 2025 to August 2026). This is the recent sample that the first trial lacked, with experience-sampling, team, and latent profile studies and meta-analyses. None of the articles is in the first trial.

- 19 have tables of statistics. Two are qualitative, with only tables of text (10.1037/apl0001400 and 10.1037/apl0001445).
- The start of nearly every table was read as text (a few captions were missed), and 12 pages also as images, which show spanners, rules, bold type, and superscripts. Online supplements were not read.
- "Tried" means with the committed version 32155db.

### Ideas

| Idea | Articles | apa7 now | Suggestion |
|---|---|---|---|
| **1. Several outcomes side by side** (again) | 10: Li, Holtz, Yoon, Xu, Peschmann, Sharma, Bernerth, Hoseingholizade, Mai, Spoelma. Two levels of spanners are common: the outcome over the models (Bernerth, Sharma) or the model over the outcomes (Li, Yoon, Spoelma) | Tried: lists of models with different outcomes now work, with each model under a heading. Models side by side are being added | Spanners of two levels, for several models of each of several outcomes |
| **12. Estimate and *SE* in one cell** (again) | 8: Li, Xu, Rai, Sharma, Mai, Spoelma, Dwivedi (with *p* in brackets), Chu (with the CI in brackets) | Being added | As before, and an estimate with its CI |
| **10. Reliabilities on the diagonal of a correlation matrix** (again) | 6: Li, Yoon, Xu, Alameer, Bernerth, Hoseingholizade. Usually in parentheses, with a dash for variables without one | As before | As before, in parentheses |
| **9. Both triangles of a correlation matrix used** (again) | 5: Li, Alameer, and Spoelma (within and between persons or teams), Holtz and Hoseingholizade (two studies) | As before | As before. See idea 5 |
| **5. Within- and between-person (or group) statistics** (again) | 5: Li, Holtz, Alameer, Spoelma, Hoseingholizade | No function found | One table for clustered data: within-group correlations in one triangle and between-group correlations in the other, with *M*, both *SD*s, and the ICC (Li, Alameer, Spoelma) |
| **16. Predictors under headings** (controls, Level 1, Level 2, interactions) | 5: Li, Yoon, Sharma, Bernerth, Spoelma | Mixed models have headings for fixed and random effects. No argument found for the user's own headings | An argument with named groups of predictors |
| **8. Sequences of model comparisons under headings** (again) | 4: Li and Hoseingholizade (measurement models by study), Holtz, Alameer, and Hoseingholizade (number of profiles by study) | As before | As before |
| **14. Groups that differ marked with superscript letters**, instead of a table of pairs | 3: Holtz, Alameer; Hoseingholizade has a column such as 2 > 1 | `apa_pairwise()` and `apa_contrasts()` have a row per pair. No option for letters found | Letters or a column of differences in `apa_means()` |
| **15. Latent profile analysis**: fit by number of profiles, profile means with CIs, and predictors of the profile | 3: Holtz, Alameer, Hoseingholizade | Not tried. `apa_clusters()` is the closest function | Wait. Most of these analyses are done in Mplus |
| **6. Several meta-analyses in one table** (again) | 3: Lievens, Xi (a row per meta-analysis, in the style of Hunter and Schmidt, with credibility intervals and corrected correlations), Zhang (a row per property) | As in the *JPSP* trial, for metafor models | As before. Tables in the style of Hunter and Schmidt would need another package as the source |
| **3. One row per model** (again) | 2: Chu (a row per study, with the interaction and both simple effects in columns), Zhang | No function found | As before |
| **4. Separate columns for statistics** (again) | 1: Mai (with the median and two percentiles). Sharma has the minimum and maximum beside the correlations | As before | As before |
| **11. Direct, indirect, and total effects in columns** (again) | 1: Chu (mediators and outcomes in columns, studies in rows). Li and Spoelma have a row per effect, written with arrows | A row per effect, as in Li and Spoelma | As before |

### Details of the typeset tables

- Wide tables are turned sideways on the page (e.g., Li, Dwivedi, Bernerth, Zhang).
- Fit statistics and sample sizes are in rows below the coefficients, centered under each model (Peschmann, Sharma), and not in columns.
- Specific notes with superscript letters explain the coding of variables, often in the row labels (e.g., 0 = female, 1 = male).
- Two (Holtz, Dwivedi) report exact *p* values as .000, which apa7 avoids.

### Articles

| First author | Published online | DOI | Tables of interest |
|---|---|---|---|
| Chu | 2026-12-14 | [10.1037/apl0001460](https://doi.org/10.1037/apl0001460) | T3 and T5: a row per study. T6, T7, and T9: indirect effects by mediator and outcome |
| Hoseingholizade | 2026-12-14 | [10.1037/apl0001447](https://doi.org/10.1037/apl0001447) | T3: variance components with percentages. T4: number of profiles. T6: a study in each triangle. T7: means of profiles with differences |
| Li | 2026-12-14 | [10.1037/apl0001431](https://doi.org/10.1037/apl0001431) | T2: within- and between-person variance. T3 and T6: within- and between-person correlations with &alpha;. T4 and T7: path models by outcome |
| Xu | 2026-12-14 | [10.1037/apl0001451](https://doi.org/10.1037/apl0001451) | T1 and T3: &alpha; on the diagonal. T2 and T4: path models by outcome |
| Zhang | 2026-12-14 | [10.1037/apl0001454](https://doi.org/10.1037/apl0001454) | T9: three-column blocks under spanners. T10: a row per property. T11: estimates beside pairwise comparisons |
| Xi | 2026-11-30 | [10.1037/apl0001446](https://doi.org/10.1037/apl0001446) | T1 and T2: a row per meta-analysis, with *Q* tests of moderators |
| Spoelma | 2026-11-12 | [10.1037/apl0001440](https://doi.org/10.1037/apl0001440) | T1: within- and between-team correlations with statistics below. T2: two outcomes in each of two models |
| Yoon | 2026-10-26 | [10.1037/apl0001430](https://doi.org/10.1037/apl0001430) | T1 and T3: &alpha; on the diagonal. T2, T4, and T6: path models by outcome, with headings |
| Alameer | 2026-09-28 | [10.1037/apl0001424](https://doi.org/10.1037/apl0001424) | T3 and T8: within- and between-person correlations, ICC, and reliability. T6 and T9: means with letters |
| Lievens | 2026-09-28 | [10.1037/apl0001420](https://doi.org/10.1037/apl0001420) | T2 and T4–T9: a row per meta-analysis. C1 and C2: *k* and *N* below each correlation |
| Holtz | 2026-08-10 | [10.1037/apl0001411](https://doi.org/10.1037/apl0001411) | T1: a study in each triangle. T5: means with letters. T6: models by outcome |
| Stajkovic | 2026-08-03 | [10.1037/apl0001381](https://doi.org/10.1037/apl0001381) | T3: correlations |
| Mai | 2026-07-09 | [10.1037/apl0001387](https://doi.org/10.1037/apl0001387) | T1: percentiles in columns. T4: five models of three outcomes |
| Rai | 2026-04-23 | [10.1037/apl0001373](https://doi.org/10.1037/apl0001373) | T1 and T2: four models, with the *p* value below each estimate |
| Dwivedi | 2026-04-06 | [10.1037/apl0001375](https://doi.org/10.1037/apl0001375) | T2: six models, hazard ratio (*SE*) [*p*] in one cell |
| Bernerth | 2026-02-02 | [10.1037/apl0001345](https://doi.org/10.1037/apl0001345) | T3: &alpha; on the diagonal. T4 and T5: up to 12 models under four outcomes |
| Lawrence-Thomas | 2025-12-15 | [10.1037/apl0001348](https://doi.org/10.1037/apl0001348) | T2: growth models with CIs |
| Sharma | 2025-10-02 | [10.1037/apl0001311](https://doi.org/10.1037/apl0001311) | T3: seven Cox models. T5: models under outcomes |
| Peschmann | 2025-07-28 | [10.1037/apl0001300](https://doi.org/10.1037/apl0001300) | T4–T9: growth models side by side, fit statistics below |

## Second trial: *Journal of Personality and Social Psychology* (2026-12-28, draft)

### Sample and its limits

38 articles supplied by the maintainer as PDFs of the published version, all in the 2026 issues and all from the section Attitudes and Social Cognition. Most report several experiments, which the first *JPSP* trial lacked. The journal's other two sections are not represented. None of the articles is in the first trial.

- 24 have tables of statistics. The other 14 have only tables of text.
- The start of the tables of statistics was read as text, and 56 pages also as images. Online supplements were not read.
- "Tried" means with the committed version 72d9b38.

### Ideas

| Idea | Articles | apa7 now | Suggestion |
|---|---|---|---|
| **18. Several studies in one table** | 13: Mlynski, Choi, Prinzing, Mayiwar, Wang, Kim, Teas, Solomon, Chu, Tracy, Goksel, Vrantsidis, Waldfogel. Demographics (Teas, Solomon, Chu, Tracy), correlations (Mlynski, Kim, Goksel), tests (Kim, Solomon, Waldfogel), and models or estimates (Mlynski, Prinzing, Mayiwar, Vrantsidis) | Tried: works in `apa_descriptives()` (`by`) and in `apa_parameters()` (a list named by study). `apa_cor()` stops with three data frames. `apa_htest()` takes one data frame. Binding its tables by hand gives a *t* column for each *df*, because the *df* is in the column name | `apa_cor()`: three or more samples under headings. `apa_htest()`: a list of data frames, or a grouping column, with a row or heading per study |
| **3. One row per model or outcome**, with only the key effects (again) | 5: Lisnek, Tracy, Fay, Soter, Vrantsidis. Often the contrasts between conditions in columns, and a row per outcome (Fay, Soter) | Tried: `apa_contrasts()` stops with a list of models. `apa_parameters(models = "columns")` has the outcomes in columns and all of the terms in rows | Lists of models in `apa_contrasts()`, with a row or heading per outcome, and an option for contrasts in columns. Then a choice of terms for `apa_parameters()` |
| **17. Estimate and CI in one cell**, e.g., 0.82 [0.57, 1.07] | 5: Prinzing, Mayiwar, Dawtry, Vrantsidis, Waldfogel. Mlynski has RMSEA with its CI in one cell. Chu (second *JAP* trial) also has an estimate with its CI | Tried: `"Coefficient_CI"` is not a column (the warning suggests `"Coefficient_SE"`) | `"Coefficient_CI"`, made like `"Coefficient_SE"` |
| **19. *M* (*SD*) by the cells of a factorial design**, with a spanner for each level of one factor | 4: Vaz, Contractor, Goksel, Soter | Tried: `by` in `apa_descriptives()` takes one variable. One variable with all of the cells gives the right numbers, but no spanners. `apa_means()` takes two factors, for one outcome, with model-based means and *SE*s | Two variables in `by`, the first as spanners |
| **4. Separate columns for statistics** (again) | 3: Olivett, Choi, Kim | Tried: works (`summary_functions`) | None |
| **1. Several outcomes side by side** (again) | 2: Prinzing, Soter | Tried: works (`models = "columns"`) | None |
| **11. Indirect effects in columns** (again) | 2: Goksel (beside the *a* and *b* paths), Waldfogel | A row per effect | As before |
| **2. Correlations between two sets of variables** (again) | 1: Lim | Works (`columns`) | None |
| **8. Model comparisons under headings** (again) | 1: Mlynski (15 pairs of factor models) | Works (a list of lists of models) | None |
| **14. Groups that differ marked with letters** (again) | 1: Vaz, on *M* (*SD*) and on difference scores | `apa_means()` has letters, but `apa_descriptives()` does not | As in `dev/priorities.md`. Low priority |
| **16. Predictors under headings** (again) | 1: Mayiwar | Works (`predictor_headings`) | None |

### Tables of limitations

At least 25 of the 38 articles have a table of limitations: two or three columns of text, often with headings such as internal and statistical validity. `apa_flextable()` can make them from a data frame (tried, with `row_title_column`). They need no new function, but an example in an article would show how.

### Problem in apa7 found while testing

- `apa_flextable(row_title_column = )` leaves out the heading of a group with only one row, and hides the column, so the group's name is not in the table. The code does this on purpose (`column_n > 2` in `R/flextable.R`), but the help page does not say so, and there is no warning.

### Details of the typeset tables

- *M* (*SD*) in one cell is the usual form for experiments, with *n* in the column headings, as in `apa_descriptives()`.
- Only one of the experiments' tables of means has letters. Most give the tests in the text, which `apa_text()` can write.
- Statistics missing from a study are left blank (Choi, Vrantsidis) or shown as NA (Mlynski, Mayiwar, Chu).
- Bold type marks significant results (Fay, Lim) or the rows of interest (Heidrich).
- For the same model in two studies, one article has the studies under each statistic (*b*, 95% CI, *t*, *p*), so that estimates are next to each other (Mlynski). Others have the statistics under each study.

### Articles

| First author | DOI | Tables of interest |
|---|---|---|
| Vaz | [10.1037/pspa0000479](https://doi.org/10.1037/pspa0000479) | T1–T5: *M* (*SD*) by target and morality, with letters |
| Mlynski | [10.1037/pspa0000443](https://doi.org/10.1037/pspa0000443) | T1 and T3: factor models by study. T5: correlations of two studies, interleaved. T6–T8: mixed models, with the random effects in a strip below |
| Choi | [10.1037/pspa0000487](https://doi.org/10.1037/pspa0000487) | T1 and T2: a row per study, a spanner per measure |
| Prinzing | [10.1037/pspa0000481](https://doi.org/10.1037/pspa0000481) | T2: three outcomes side by side, two surveys under headings, *b* [CI] in one cell |
| Mayiwar | [10.1037/pspa0000444](https://doi.org/10.1037/pspa0000444) | T5: original study, replication, and generalizability test side by side, with Bayes factors |
| Olivett | [10.1037/pspa0000461](https://doi.org/10.1037/pspa0000461) | T1–T3: *M* and *SD* columns under each condition |
| Heidrich | [10.1037/pspa0000478](https://doi.org/10.1037/pspa0000478) | T1–T6: estimates and CIs by condition, key rows in bold |
| Wang | [10.1037/pspa0000452](https://doi.org/10.1037/pspa0000452) | T2: reliability by study. T3: two correlations for each of eight countries |
| Contractor | [10.1037/pspa0000476](https://doi.org/10.1037/pspa0000476) | T4, T7, and T9: *M* (*SD*) in a factorial design. T5, T8, and T10: effect size beside each coefficient |
| Lisnek | [10.1037/pspa0000440](https://doi.org/10.1037/pspa0000440) | T1 and T3–T7: correlations with *M* (*SD*) by condition. T2: one row per outcome |
| Kim | [10.1037/pspa0000490](https://doi.org/10.1037/pspa0000490) | T3: correlations of five studies under headings. T4: comparisons of means from five studies |
| Teas | [10.1037/pspa0000489](https://doi.org/10.1037/pspa0000489) | T1 and T3: demographics by study |
| Axt | [10.1037/pspa0000480](https://doi.org/10.1037/pspa0000480) | T2: descriptives and reliability, tasks under headings. T3 and T4: one-sample *t* tests |
| Solomon | [10.1037/pspa0000470](https://doi.org/10.1037/pspa0000470) | T2: a row per sample (27 samples). T4: manipulation checks by study |
| Chu | [10.1037/pspa0000475](https://doi.org/10.1037/pspa0000475) | T1: exclusions and demographics of eight studies |
| Dawtry | [10.1037/pspa0000472](https://doi.org/10.1037/pspa0000472) | T1 and T2: *B* [CI] in one cell |
| Lim | [10.1037/pspa0000485](https://doi.org/10.1037/pspa0000485) | T2: correlations between two sets, significant ones in bold |
| Tracy | [10.1037/pspa0000486](https://doi.org/10.1037/pspa0000486) | T2: exclusions by study. T3–T8 and T10: key effects by outcome, with and without covariates |
| Goksel | [10.1037/pspa0000477](https://doi.org/10.1037/pspa0000477) | T1–T5: *M* (*SD*) by condition. T6: indirect effects beside their paths. A4: correlations by study |
| Fay | [10.1037/pspa0000467](https://doi.org/10.1037/pspa0000467) | T4 and T6: a row per outcome, three contrasts side by side. T5 and T7: stepwise models |
| Soter | [10.1037/pspa0000474](https://doi.org/10.1037/pspa0000474) | T3–T5 and T7: contrasts by measure. B1–B3: *M* (*SD*) by condition |
| Vrantsidis | [10.1037/pspa0000495](https://doi.org/10.1037/pspa0000495) | T3: a row per study, estimate [CI] in one cell |
| Onyeador | [10.1037/pspa0000498](https://doi.org/10.1037/pspa0000498) | T2: correlations |
| Waldfogel | [10.1037/pspa0000492](https://doi.org/10.1037/pspa0000492) | T3: equivalence tests of five studies. T4 and T5: moderated mediation |

Only tables of text: Apfelbaum (482), Atir (483), Catapano (473), Eskreis-Winkler (468), Kardas (469), Kundro (457), Kurdi (491), Mileva (454), Raveendhran (494), Reich (450), Rodriguez-Mincey (488), Schöne (458), Speer (484), and Yin (493). The numbers are the last three digits of the DOI, 10.1037/pspa0000xxx.

## Across journals

Articles with each idea, of 107 (13 and 38 in the two trials with *JPSP*, 11 *Psychological Assessment*, 9 and 21 in the two trials with the *Journal of Applied Psychology*, 15 *Journal of Educational Psychology*). Ideas 10 to 12 were added in the third trial, 13 in the fourth, 14 to 16 in the fifth, and 17 to 19 in the sixth (the second with *JPSP*). Earlier articles were checked again for them only in the notes above, so their counts for the earlier trials may be low. Ideas 14 to 16 were counted only in the fifth and sixth, and 17 to 19 only in the sixth (&ndash; = not counted).

| Idea | *JPSP* 1 | *JPSP* 2 | *PA* | *JAP* 1 | *JAP* 2 | *JEP* | Total |
|---|---|---|---|---|---|---|---|
| 1. Several outcomes side by side | 5 | 2 | 1 | 5 | 10 | 1 | 24 |
| 12. Estimate and *SE* in one cell | 1 | 0 | 0 | 2 | 8 | 6 | 17 |
| 4. Separate columns for *M*, *SD*, range, and others | 2 | 3 | 2 | 1 | 1 | 7 | 16 |
| 18. Several studies in one table | – | 13 | – | – | – | – | 13 |
| 10. Reliabilities on the diagonal | 1 | 0 | 0 | 5 | 6 | 0 | 12 |
| 5. Within- and between-person statistics | 2 | 0 | 1 | 2 | 5 | 1 | 11 |
| 8. Sequences of model comparisons under headings | 1 | 1 | 1 | 1 | 4 | 3 | 11 |
| 3. One row per model | 3 | 5 | 0 | 0 | 2 | 0 | 10 |
| 9. Both triangles of a correlation matrix | 1 | 0 | 1 | 1 | 5 | 2 | 10 |
| 2. Correlations between two sets of variables | 3 | 1 | 2 | 1 | 0 | 0 | 7 |
| 11. Direct, indirect, and total effects in columns | 0 | 2 | 0 | 1 | 1 | 3 | 7 |
| 16. Predictors under headings | – | 1 | – | – | 5 | – | 6 |
| 6. Several meta-analyses in one table | 2 | 0 | 0 | 0 | 3 | 0 | 5 |
| 17. Estimate and CI in one cell | – | 5 | – | – | – | – | 5 |
| 14. Groups that differ marked with letters | – | 1 | – | – | 3 | – | 4 |
| 19. *M* (*SD*) by the cells of a factorial design | – | 4 | – | – | – | – | 4 |
| 13. The same model in several groups | 0 | 0 | 0 | 1 | 0 | 2 | 3 |
| 15. Latent profile analysis | – | 0 | – | – | 3 | – | 3 |
| 7. Loadings by group side by side | 0 | 0 | 1 | 0 | 0 | 0 | 1 |

---

Drafted with AI assistance (Claude Opus 5.6, Anthropic). Reviewed and edited by [name and title, after review], CEHD, Temple University.
