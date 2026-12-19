# Analysis decisions

The workflow answers an association question about recorded vaccine uptake. It does not estimate vaccine effectiveness, a causal effect of tobacco use or a mediated effect. The differences below can change the analytic sample and estimates. Reconcile results against the approved study protocol before reporting.

## Cohort and inputs

All inputs use `GUMM85ID`. Column names are matched without regard to case. Preserve leading zeros and store long IDs as text at the source. Missing or repeated survey IDs stop the analysis, including repeats across waves. Resolve those cases according to the sampling protocol before proceeding. This workflow assumes independently sampled waves with one row per person.

| Source | Required fields in addition to the ID |
| --- | --- |
| Both FinSote years | `IKA2`, `Sukupuoli`, `educ_years`, `maritalstatus`, `kieliryhma`, `involvement_attend_j`, `fs_shp_koodi`, `smoke_cur_never` and `smoke_altprod_` followed by `snus`, `nic_ecig`, `non_nic_ecig` or `nic_substitute` |
| FinSote 2018 | `consent_reg`, `rg_N1`, `rg_stratum1`, `w_analysis1` |
| FinSote 2020 | `rg_N_suomi`, `rg_stratum_suomi`, `w_analysis_suomi` |
| Vaccination SAS extract | `laakeaine`, `vaccine_name`, `laake_kauppanimi`, `rokote_eranro`, `vaccine_date`, `kaynti_alkoi_pvm` |
| TTR Excel sheet 1 | `tilastointipvm` and, if present, `Mikrobi` |

- The 2018 cohort requires `consent_reg == 1`. The 2020 data are assumed eligible as supplied. Verify this against the linkage permissions for that wave.
- Education uses within-wave `ntile(educ_years, 3)` before the consent filter, as in the export. Equal values can be split in source order. The categories describe relative education within a wave.
- Smoking codes 1–4 mean daily, occasional, former and never. Snus, e-cigarettes and nicotine replacement combine 1 and 2 as current use. Codes 3 and 4 indicate former and never use. Never users are the references. Inspect [R/baseline.R](R/baseline.R) for all recodes.
- The analysis requires observed age, sex, education tertile, marital status, language, social participation, hospital district and both dose outcomes. The five tobacco variables can have missing responses. The snus table uses available education measures. The original baseline did not supply BMI.

## Vaccination rules

1. Use the 2022 vaccination extract referenced by the original cleaning script. `dose_end = NULL` includes all dated doses in that extract. Set an inclusive endpoint in the settings if the protocol specifies a cutoff. The outcome counts recorded doses regardless of brand or recommended schedule.
2. Fill blank product names from `laake_kauppanimi`. A blank date, a dot or a missing date may use `kaynti_alkoi_pvm`. Native dates, UTC timestamps, YYYYMMDD, YYYY-MM-DD, YYYY/MM/DD and D.M.YYYY strings are supported. Resolve numeric serial dates with the correct origin before use. A malformed date stays unresolved. No dates are inferred from another participant's batch.
3. [config/batches.csv](config/batches.csv) contains the original ingredient-specific batch overrides and exclusions. Case and whitespace are normalized and matching is exact. The mapping reflects local cleaning decisions and needs review against the data dictionary. Keep batch strings as text. Leading zeros matter.
4. J07BX03 records are retained unless excluded by the batch table. Unresolved product labels in this group remain visible in the audit. J07 and −1 use the original Moderna name rules. Codes 0 and −2 use normalized product names. Broader aliases and batch overrides require a batch observed in a qualifying source group. Review [R/vaccinations.R](R/vaccinations.R) if product aliases change.
5. The default retains the first date for each known participant–batch pair, then one record per participant and day. Missing batch numbers never collapse different days. Repeat batches can reflect real doses. For a sensitivity run, set `cfg$deduplicate_batches <- FALSE` to use distinct days only.
6. Each participant contributes one row with dose dates in order. An unresolved date leaves each as-yet-unreached threshold unknown. A participant with two dated doses and one undated record qualifies for the two primary thresholds but has unknown three-dose status. Audit interval estimates exclude participants with any unresolved dose date.

## Main analysis

The survey design uses independent respondents, the supplied analysis weights and finite population corrections, and distinct strata by wave. Design construction precedes the complete-covariate restriction. Verify that `rg_N` represents a stratum population size or sampling fraction and that the supplied wave weights target the desired pooled population. No additional cross-wave rescaling is applied.

Each model is fit separately for smoking and snus and for at least one and at least two recorded doses. Covariates enter as factors except age. The specifications follow the original adjustment sequence.

| Model | Terms |
| --- | --- |
| M1 | Tobacco exposure |
| M2 | M1 plus sex and natural cubic spline terms for age |
| M3 | M2 plus education tertile, marital status, mother tongue, social participation and hospital district |

The change from `pspline` to an explicit natural spline uses four degrees of freedom by default. Age is observed throughout the analytic sample, so the same basis is used for imputation and estimation. The age and sex model for two doses uses a Wald F test to compare the spline with linear age. This diagnostic never changes the prespecified model automatically.

The imputation model targets only incomplete tobacco variables. Binary targets use logistic regression and unordered multicategory targets use multinomial regression. Predictors include the other tobacco variables, adjustment terms, wave-specific strata, log weight and both recorded outcomes. The predictor matrix is passed to MICE before estimation. Identifiers and raw registry dates are excluded. Defaults are 20 imputations, 10 iterations and seed 99. Check traces, sparse categories, logged events and imputation distributions before interpreting results. Revisit the missing-at-random assumption and the adequacy of the design predictors for these surveys.

Each completed dataset gets its own survey-weighted quasi-Poisson fit with a log link. The workflow combines log coefficients and their survey covariance matrices using Rubin's rules and complete-data residual degrees of freedom. It then exponentiates the estimate and t-based limits. The no-missing-data path uses one survey fit directly. `max_fitted_above_1` reports the largest count of fitted values above one in any completed dataset. Inspect large counts before using the model for individual predictions.

Descriptive weighted means and percentages are averaged over completed datasets with a defined denominator. `n_min` and `n_max` give the range of unweighted denominators. `sets_used` gives the number of contributing datasets. These tables provide point estimates only. Before-first-dose percentages use recipients of at least one dose. Between-dose percentages use recipients of at least two.

## Infection timing and exploratory models

TTR follow-up starts strictly after 1 February 2020 and ends on 23 August 2021 or the earlier configured dose endpoint. If `Mikrobi` exists, the code keeps the configured COVID label. Otherwise the file must already contain only COVID cases. Repeated reports on a person-day count once. Distinct dates can contribute to more than one interval for the same person. Reports on a dose day do not establish which event happened first.

The old two-dose timing flags required the outcome to have occurred. One model also contained its own response on the right-hand side. Main models now omit these timing variables. Optional analyses use the following windows.

| Model | Additional predictors beyond M3 |
| --- | --- |
| M4 | Any recorded infection before dose 1 or through the end of TTR follow-up if dose 1 is absent |
| M5 | For the two-dose outcome, any infection after dose 1 and before dose 2, ending at TTR follow-up if dose 2 is absent. Participants without dose 1 have no such interval and are coded zero |
| M6 | For the two-dose outcome, both M4 and M5 indicators |

The opportunity to observe infection depends on vaccination timing. These comparisons are exploratory, including when both registers have the same cutoff. When enabled, the timing indicators also enter imputation as auxiliary predictors, so the M1–M3 estimates can differ slightly across runs. Unresolved case or dose dates exclude a person from the timing models. If that changes the sample, `M3_timing` repeats M3 on the same restricted group for comparison.

## Package references

See the documentation for [survey design](https://r-survey.r-forge.r-project.org/pkgdown/docs/reference/svydesign.html), [survey regression](https://r-survey.r-forge.r-project.org/pkgdown/docs/reference/svyglm.html), [MICE predictor matrices](https://amices.org/mice/reference/mice.html) and [MIcombine](https://rdrr.io/cran/mitools/man/MIcombine.html).
