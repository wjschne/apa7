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

## Across journals

Articles with each idea, of 24 (13 *JPSP*, 11 *Psychological Assessment*):

| Idea | *JPSP* | *PA* | Total |
|---|---|---|---|
| 1. Several outcomes side by side | 5 | 1 | 6 |
| 2. Correlations between two sets of variables | 3 | 2 | 5 |
| 4. Separate columns for *M*, *SD*, range, and others | 2 | 2 | 4 |
| 3. One row per model | 3 | 0 | 3 |
| 5. Within- and between-person statistics | 2 | 1 | 3 |
| 6. Several meta-analyses in one table | 2 | 0 | 2 |
| 8. Sequences of model comparisons under headings | 1 | 1 | 2 |
| 9. Both triangles of a correlation matrix | 1 | 1 | 2 |
| 7. Loadings by group side by side | 0 | 1 | 1 |

---

Drafted with AI assistance (Claude Opus 5.6, Anthropic). Reviewed and edited by [name and title, after review], CEHD, Temple University.
