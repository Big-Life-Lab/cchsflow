# CEP-019: Employment status

**Issue**: #199
**Branch**: `employment` (into `dev`)
**Status**: Draft for review
**Date**: 2026-12-10

## Summary

Adds two harmonised variables based on the StatCan derived variable "working status last week":

| Variable | Label | Categories | Coverage |
|---|---|---|---|
| `LBSDWSS` | Working status last week | 1 at work, 2 absent, 3 no job, 4 permanently unable to work | PUMF 2001–2014; Master 2001–2014, 2022–2023 |
| `employment_status` | Employment status | 1 employed (at work or absent), 2 not employed | All PUMF 2001–2022; all Master 2001–2023 |

Both are worksheet recodes. No derived-variable function is needed.

## L0–L1: Source variables and availability

Sources: cchsflow-docs metadata database (v0.4.0: 613apps, DDI XML, PUMF RData, Master PDF data dictionaries) and the ODESSI DDI XML files in cchsflow-data.

| Database | Source | Source categories | Universe |
|---|---|---|---|
| cchs2001_p, cchs2001_m | `LBFADWSS` | 1–4 | 15 to 75 (DDI) |
| cchs2003_p, cchs2003_m | `LBFCDWSS` | 1–4 | not stated; assumed 15 to 75 |
| cchs2005_p, cchs2005_m | `LBSEDWSS` | 1–4 | not stated; assumed 15 to 75 |
| cchs2007_2008 to cchs2013_2014 (p, m) | `LBSDWSS` | 1–4 | 15 to 75 (DDI) |
| cchs2015_2016_p, cchs2017_2018_p | `LBFDVWSS` | 1–3 | not stated |
| cchs2015_2016_m to cchs2021_m | `LBFDVWSS` | 1–3 (613apps) | not stated |
| cchs2022_m, cchs2023_m | `LBFDVWSS` | 1–4 (Master PDF data dictionary) | not stated |
| cchs2019_2020_p, cchs2022_p | `LBFDGWSS` | 1 worked or absent, 2 no job | 18 to 64 (2019–2020 DDI) |

Missing codes are consistent across all sources: 6 valid skip, 7 don't know, 8 refusal, 9 not stated.

Not included:

- **cchs2023_p**: no 2023 PUMF metadata in the cchsflow-docs database. Add once the PUMF data dictionary is checked.
- **Master and ICES holdings**: the Master rows follow 613apps and Master PDF metadata. They have not been run against Master data. Validation at ICES or a research data centre should confirm categories, especially code 4 in 2022–2023.

## L2: Semantic mapping and decisions

1. **"Permanently unable to work" after 2014.** The 2015–2021 sources have no code 4. In the 2013–2014 PUMF, codes 3 and 4 together are 32.4% of respondents. In the 2015–2016 PUMF, code 3 alone is 32.0%, and the valid-skip share is similar (17.0% vs 15.3%). This suggests permanently unable respondents were folded into "did not have a job" rather than moved to valid skip. On that basis, `employment_status` maps 3 and 4 to "not employed" in all cycles. `LBSDWSS` (4 groups) is restricted to databases where code 4 exists. This is an inference from frequencies and should be confirmed against the 2015 derived variable documentation.
2. **Age universe.** The 2019+ PUMF (`LBFDGWSS`) covers ages 18 to 64; ages 15–17 and 65–75 are valid skip (NA::a). In the 2019–2020 PUMF, 50% of respondents are valid skip, compared with about 17% in earlier cycles. Users comparing across cycles should restrict to ages 18 to 64. This is in the variable notes.
3. **Naming.** `LBSDWSS` follows the variable-request convention (2007–2014 name). The two-group variable uses a descriptive name, `employment_status`, rather than a `_A` suffix, following the guidance in `pumf-master-harmonization.md`.

## L5: Worksheet rows

- `variables.csv`: 2 rows. Section Sociodemographics, new subject Employment.
- `variable_details.csv`: 18 rows. `LBSDWSS` is one era block (cycle-specific tokens for 2001–2005 and 2022–2023 Master, `[LBSDWSS]` default for 2007–2014). `employment_status` has two era blocks: the 4- and 3-group sources (recStart `[1,2]` to 1, 3 and 4 to 2), and the grouped 2019+ PUMF `LBFDGWSS`.
- `data/variables.RData` and `data/variable_details.RData` rebuilt.
- `Rscript exec/check-worksheets.R` passes. (Run with a UTF-8 locale, `LC_ALL=C.UTF-8`; in the plain C locale the sort check fails for the existing file too.)

## L6: Integration test on PUMF data

`integration-test-employment.R` runs `rec_with_table()` on each PUMF RData file in cchsflow-data and cross-tabulates source by harmonised values. Every valid source code mapped as expected in all 11 PUMF files.

| Database | Source | Employed (1) | Not employed (2) | NA | LBSDWSS |
|---|---|---|---|---|---|
| cchs2001_p | LBFADWSS | 73,602 | 39,026 | 18,252 | 4 groups OK |
| cchs2003_p | LBFCDWSS | 70,444 | 40,259 | 23,369 | 4 groups OK |
| cchs2005_p | LBSEDWSS | 71,683 | 38,947 | 21,591 | 4 groups OK |
| cchs2007_2008_p | LBSDWSS | 70,341 | 38,578 | 22,142 | 4 groups OK |
| cchs2009_2010_p | LBSDWSS | 64,151 | 38,473 | 21,564 | 4 groups OK |
| cchs2011_2012_p | LBSDWSS | 63,300 | 39,109 | 22,520 | 4 groups OK |
| cchs2013_2014_p | LBSDWSS | 62,254 | 41,258 | 23,950 | 4 groups OK |
| cchs2015_2016_p | LBFDVWSS | 56,040 | 35,132 | 18,487 | not offered |
| cchs2017_2018_p | LBFDVWSS | 58,808 | 36,081 | 18,401 | not offered |
| cchs2019_2020_p | LBFDGWSS | 39,378 | 13,914 | 54,960 | not offered |
| cchs2022_p | LBFDGWSS | 29,777 | 9,429 | 27,873 | not offered |

In the cchsflow-data PUMF RData, codes 6–9 are already stored as `NA`, so all missing values become NA(b) through the `else` row. With coded source data, 6 maps to NA(a) and 7–9 to NA(b); `tests/testthat/test-employment.R` checks this with synthetic data for each era block.

Single-year PUMF files (cchs2010_p, cchs2012_p, cchs2014_p) were not run; they inherit the parent cycle's source.

## Open questions

- Confirm where "permanently unable to work" respondents go in 2015–2021 (derived variable documentation).
- Confirm universe for 2003, 2005 and 2015–2018.
- Validate Master rows on Master data (ICES).
- Related labour variables (full or part-time, hours worked, job status over the past year) could follow in a later CEP.
