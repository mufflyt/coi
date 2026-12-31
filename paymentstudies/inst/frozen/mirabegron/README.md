# Myrbetriq payments and prescribing, plan version 1.0

Question: after an OBGYN's first industry payment about Myrbetriq, is the doctor
more likely to prescribe it in the next calendar year than similar OBGYNs not
paid about it? The answer is an association.

## Built on the existing code

| Step | Existing code | What changed |
|---|---|---|
| Find the drive | researchpaths, `resolve_duckdb()` | Copied unchanged |
| Payment column names by year | midwifery, `op_npi_column()`, `op_profile_column()` | Copied unchanged |
| Profile ID to NPI | midwifery, `op_profile_pairs()` and its rule that drops IDs with two NPIs | Learns from 2015 to 2024, not 2021 to 2025, then uses CMS's profile file and OP_Matched from `2.1_Match_OP_NPPES.R` |
| Find Part D by drug | isochrones, `discover_part_d_tables()`, `extract_part_d_year()` | Copied unchanged, then a check for drug names |
| Pick OBGYNs | coi, `_del_0_Prescriber_Prep.R` | Same four specialty names, plus the 2022 list |
| Load prescriptions | coi, `3_1_Load_Data.R` (Prescriber) | Its own join, copied, with each year's table put in. Reads the drive's tables, adds claims |
| Load payments | coi, `3_1_Load_Data.R` (OP) | Its own join, copied, now by NPI. Columns by name, not position. All five product fields |
| Split shared payments | coi, `3_1_Load_Data.R` (PaySum) | Dollars divided once, not twice |
| Drug list | coi, `Payment_Class.csv` | Adds Myrbetriq, Gemtesa and generic names |
| Add the drug class | coi, `3_2_Buld_Output R1.R`, two joins | Payments: copied word for word. Prescriptions: also matched on the generic name. The list is first widened to every spelling, so stray spaces no longer matter |
| Combine payments by drug | coi, `4_3_Table_3.R` | Copied. Keeps each payment apart, because the plan dates it. Feeds the monthly payments, Addendum 1's payment groups and Addendum 2's earlier contact |
| Yearly tables | coi, `3_2_Buld_Output R1.R` | One table each for payments and claims. A hidden count is never zero |

The five copied statements are in `existing/coi_sql.R`, with the script and line each
came from. `fit_coi_sql()` puts today's names in and stops if an old name isn't there.
Dropbox's coi2 folder holds the same scripts as mufflyt/coi.

New, and why:

| Step | Closest old script | Why it stays new |
|---|---|---|
| First payment and comparison groups | None | No old script dates a doctor's first payment |
| Adjustment and confidence interval | `Model all classes 2020.01.30.R` (MCMCglmm) | Breaks the plan: running payment totals against days of supply, with hidden counts as zero |
| Earlier trend, sensitivity analyses, Figure 1, joint band, trend removed | None | Missing |
| Doctor-by-year table | `3_2_Buld_Output R1.R`, year grid | Already follows it, but the grid fills absent years with zero. The plan leaves them out |
| Table 1 | `4_1_Table_1.R` | Totals all years and needs age and school. The plan wants 2013 and 2014, weighted |
| Payment type | `4_2_Table_2.R` | One total for each type. Addendum 1 needs each doctor's first year |
| Payment size in Addendum 1 | Docs for Dollars, `categories.csv` | Twelve fixed dollar bands. Addendum 1 fixed quarters. Addendum 3 uses the bands |
| Dose response | `Model all classes 2020.01.30.R` | It used running totals and read hidden counts as zero only |
| Region | Docs for Dollars, `Regions.csv` | The ACOG districts. The plan uses the four census regions |
| Doctors with two profile IDs | Docs for Dollars, `merge.R` | Drops them. The plan keeps them, and drops an ID that has two NPIs |
| Matching doctors by name | Docs for Dollars, `2_0_0_GOB_OP_Match.R`; coi, `2.1_Match_OP_NPPES.R` | The files now carry NPIs. The second script's saved matches still fill the gaps |
| Stop checks, lock on the main result, hiding small groups | None | Missing |

## Where the old scripts differ from the plan

The plan was followed and not changed.

- `3_1_Load_Data.R` kept a 2016 or 2017 payment only when its first product was a
  drug. The plan counts Myrbetriq in any of the five fields.
- `4_4_OutputForStats.R` dropped doctors in some territories or missing from
  Physician Compare. The plan keeps them.
- The old outcome was days of supply. The plan uses at least 11 claims.
- The payments database has a ready-made crosswalk table, which keeps the first
  NPI when a profile ID has two. The plan leaves such IDs out.

## Run it

Needs R 4.3 or later with assertthat, DBI, dplyr, duckdb, purrr, readr, rlang,
stringr, tibble, tidyr and testthat. From this folder:

    Rscript run_tests.R
    Rscript run_study.R check
    Rscript run_study.R trial supplement.csv op_matched.csv
    Rscript run_study.R full  supplement.csv op_matched.csv

`supplement.csv` stands for CMS_Open_Payments_Profile_Supplement.csv and
`op_matched.csv` for OP_Matched_smaller.csv. Give them in that order, because an
earlier source wins. If a database isn't on the MufflySamsung drive, set
MYRBETRIQ_PAYMENTS_DUCKDB or MYRBETRIQ_PARTD_DUCKDB to its full path.

- **check** counts each file's rows and sets them beside the counts in your notes.
- **trial** sends 100 random OBGYNs through every loading step and shows no result.
- **full** runs the stop checks first and stops if any fails.

## Addendum 1

After `run_study.R full` has written `tables/estimates.csv`, with the same two link
files in the same order:

    Rscript run_added.R trial supplement.csv op_matched.csv
    Rscript run_added.R full  supplement.csv op_matched.csv

- **trial** puts 5,000 random OBGYNs through every added analysis and shows no result.
  The main run's 100 would hold only about three newly paid doctors.
- **full** repeats the stop checks and the main result, then writes six tables to
  `tables_added/`. The added estimates are saved after each group of analyses.
- It needs no package beyond the ones above. The figure is drawn from the tables.

| Table | Holds |
|---|---|
| table_1 | Characteristics, with standardized differences before and after adjustment |
| added_estimates | Every estimate in the addendum, one row each |
| drift_bounds | How strong the earlier trend would have to be to explain the result |
| relative_size | The relative difference |
| payment_year_average | Separate models by payment year, averaged |
| missing_early | Doctors with no Part D row in 2013 or 2014, whose early claims count as zero |

## Addendum 2

After `run_study.R full`, with the same link files in the same order:

    Rscript run_second.R trial supplement.csv op_matched.csv
    Rscript run_second.R full  supplement.csv op_matched.csv

It repeats the stop checks and the main result, then writes five tables to
`tables_second/`. It needs no new package.

| Table | Holds |
|---|---|
| contact_estimates | Main result and earlier trend, adjusted for and then limited to earlier contact |
| contact_balance | Standardized differences in contact, before and after adjustment |
| contact_drift_bounds | The drift bounds for both contact versions |
| timing_estimates | First paid January to June against July to December of the same year |
| trend_removed | The Figure 1 numbers with and without the earlier trend, each with its own interval and one joint 95% band for all the years |

## Addendum 3

Does more Myrbetriq prescribing follow more Myrbetriq dollars? After `run_study.R
full`, with the same link files in the same order:

    Rscript run_third.R trial supplement.csv op_matched.csv
    Rscript run_third.R full  supplement.csv op_matched.csv

It repeats the stop checks and the main result, then writes four tables to
`tables_third/`. It needs no new package.

| Table | Holds |
|---|---|
| dose_slopes | More claims, or a larger share, for each doubling of dollars or payments, with the widest limits for hidden counts, the test for bending and the checks |
| dose_bands | Each band of dollars or payments, and its distance from the lowest one |
| dose_against_unpaid | Each band against unpaid doctors, with the plan's own estimate |
| dose_reading | The reading rule, applied |

`inputs/dollar_bands.csv` is `categories.csv` from Docs for Dollars, copied. Its bands
above $100 are joined when it is read. `determine_cat.R`, which used that file, looks
for a variable it never sets, so only its rule is reused. The dollars come from
`combine_payments()`, copied from coi's `4_3_Table_3.R`.

## Addendum 4

Four parts, set out on December 28, 2026: the earlier trend with three earlier steps in
doctors first paid from 2017, the number of claims with hidden counts as 0 and then as
10, the plan's other drugs, and the protocol's own comparison for 2014 to 2017.

Gemtesa needs the 2023 and 2024 Part D files by drug. They go into a database of their
own, so the ten earlier years stay as they are:

    Rscript load_later.R <new database file> <2023 csv> <2024 csv>
    export MYRBETRIQ_PARTD_LATER_DUCKDB=<new database file>

Without it, everything else still runs and Gemtesa is read for 2021 only. Then, after
`run_study.R full`, with the same link files in the same order:

    Rscript run_fourth.R trial supplement.csv op_matched.csv
    Rscript run_fourth.R full  supplement.csv op_matched.csv

It repeats the stop checks and the main result, then writes seven tables to
`tables_fourth/`. It needs no new package.

| Table | Holds |
|---|---|
| long_trend | Four years before to one year after, in one fixed set of doctors, with and without the earlier trend |
| long_trend_bounds | The drift bounds from three earlier yearly steps |
| long_trend_summary | The yearly earlier trend, its joint band, and the main analysis in the same doctors |
| hidden_counts | The number of claims with hidden counts as 0, as 10 and at the widest limits |
| other_drugs | Five drugs with their earlier trend and Holm p value, and five added checks |
| protocol_comparison | Paid against unpaid, 2014 to 2017, for eight classes and two kinds of payment |
| fourth_reading | The reading rules, applied |

`inputs/protocol_classes.csv` and `inputs/acog_districts.csv` are the coi files
`Payment_Class.csv` and `Crosswalk_ACOG_Districts.csv`, unchanged, with their known
faults. `inputs/other_drugs.csv` is new. The loading steps are the main run's, called
again after the lock. The old MCMCglmm model isn't used, because it reads hidden counts
as zero and running totals as payments.

## Addendum 5

The labeled update with the 2023 and 2024 files, set out on December 28, 2026: first
payments through 2023 and prescribing through 2024, the new payment years alone, the
longer look at the earlier trend, the figure by year, and the later-paid comparison.
It never replaces the main result. With MYRBETRIQ_PARTD_LATER_DUCKDB set as for
Addendum 4, and the same link files in the same order:

    Rscript run_fifth.R trial supplement.csv op_matched.csv
    Rscript run_fifth.R full  supplement.csv op_matched.csv

It stops unless it first repeats the main result, and unless first payments in 2015 to
2021 give the same doctors and changes again with the new files loaded. It needs both
new files, no new package, and writes six tables to `tables_fifth/`.

| Table | Holds |
|---|---|
| update_estimates | All years, the new years alone and later-paid doctors, each with its earlier trend |
| update_long_trend | Four years before to one year after, first paid 2017 to 2023 |
| update_long_trend_bounds | The drift bounds for that group |
| update_long_trend_summary | The yearly earlier trend, its joint band, and the main analysis in the same doctors |
| update_by_year | Three years before to three after, with and without the earlier trend |
| fifth_reading | The reading rules, applied |

A size is put in words when it would give away 1 to 10 doctors next to a number that
was already reported.

## Addendum 6

One definition of an OBGYN in every year, set out on the study page on December 28,
2026. It leaves out the 2022 list and uses only the specialty in Medicare's own files by
drug: obstetrics, gynecology or gynecologic oncology. It is a labeled check and never
replaces the main result. With MYRBETRIQ_PARTD_LATER_DUCKDB set as for Addendum 5, and
the same link files in the same order:

    Rscript run_sixth.R trial supplement.csv op_matched.csv
    Rscript run_sixth.R full  supplement.csv op_matched.csv

It still needs the 2022 list, because it stops unless it first repeats the main result.
It also stops unless everyone it leaves out is on that list. It needs no new package and
writes three tables to `tables_sixth/`.

| Table | Holds |
|---|---|
| definition_origins | How many of the main analysis's doctors Medicare calls OBGYNs, and how many only the list does |
| definition_estimates | Four versions of the definition, each with its earlier trend |
| sixth_reading | The reading rules, applied |

Run on the real files on December 28, 2026, with all 643 checks passed: the main result
doesn't depend on the 2022 list.

## Addendum 7

Description only, set out on the study page on December 28, 2026. It counts every general
payment for Myrbetriq to the study's OBGYNs by calendar year and by Open Payments' own
type, 2013 to 2024, and gives the odds of a first Myrbetriq payment by gender,
subspecialty, ACOG district and early prescribing, for a forest plot in place of the
paper's Table 1. Gender that the 2022 list doesn't give is missing (NA) here, not a
group. The main analysis is unchanged: it still adjusts for census region and keeps
unlisted gender as its own group. With the same link files in the same order:

    Rscript run_seventh.R trial supplement.csv op_matched.csv
    Rscript run_seventh.R full  supplement.csv op_matched.csv

It stops unless it first repeats the main result. It needs no new package and no later
Part D file, and writes three tables to `tables_seventh/`.

| Table | Holds |
|---|---|
| payment_types | Doctors, payments and dollars by year and type; types with 10 or fewer doctors are pooled |
| payment_characteristics | Counts and odds ratios for each level, adjusted and alone |
| missing_traits | How many doctors have no gender or no ACOG district |

Don't publish its district counts beside the old Table 1's census region counts:
together they would give away a state with 10 or fewer doctors.

## Addendum 8

Exploratory, set out on the study page on December 29, 2026, after every result above was
seen: the chance of prescribing more Myrbetriq after a payment for it. "More" is at least
11 claims in the calendar year after the first payment, and more than in the year before.
It uses the main analysis's own rows and changes neither the main result nor its
adjustment. With the same link files in the same order:

    Rscript run_eighth.R trial supplement.csv op_matched.csv
    Rscript run_eighth.R full  supplement.csv op_matched.csv

It stops unless it first repeats the main result. It needs no new package and no later
Part D file. The full step can take an hour or two, because it resamples doctors 1,000
times for every estimate. It writes six tables to `tables_eighth/`.

| Table | Holds |
|---|---|
| prescribing_plot | The forest plot's rows, the payment first, for both readings of the outcome |
| payment_versions | The payment row in seven versions, as odds and as chances |
| claims_ratio | The ratio of expected claims with hidden counts read as 0 to 10, and whether that model was stable and fits |
| payments_by_year | First and later food and beverage payments by year, with medians and quartiles |
| payment_quarters | The main estimate by quarter of the first payment, and the last quarter minus the first |
| medians | Medians and quartiles for the paper's counts and dollars |

`inputs/acog_districts_complete.csv` adds the six states the old project's list leaves
out. The old list is unchanged. District counts here are for both groups together. Don't
publish counts of paid doctors by district beside Table 1's census regions.

## Urologist count

A count and nothing else, set out on the study page on December 28, 2026: how many
urologists the plan's own definitions would leave, by payment year. It never uses who
prescribed Myrbetriq, and it changes neither the main result nor the OBGYN paper. With
MYRBETRIQ_PARTD_LATER_DUCKDB set and the same link files in the same order:

    Rscript run_urologists.R trial supplement.csv op_matched.csv
    Rscript run_urologists.R full  supplement.csv op_matched.csv

It first counts the OBGYNs with the same code and stops unless both sizes match the
locked ones. It writes four tables to `tables_urologists/`: urologist_steps,
urologist_years, urologist_links and urologist_reading. It needs no new package.

## What it reads and writes

Both databases are opened read-only. Memory is capped at 8 GB, spill space at
4 GB. Tables of group totals go to `tables/`. Groups of 1 to 10 doctors are
hidden and no doctor is named. `inputs/obgyn_reference_list.csv` holds NPIs, so
keep this folder private. A copy without that file has to be given it first.

## Where it stands

- Run on the real files on December 26, 2026, on Tyler's Mac with R 4.6.2 and
  duckdb 1.5.5. All 126 tests and all stop checks passed first. The Part D files by
  drug came from data.cms.gov that day, because the drive no longer had them.
- Code fix, December 26, 2026: DuckDB read the text NA in the reference list as a
  word, so a doctor with no listed subspecialty became "Other", not "General". The
  loader now reads NA and an empty field as missing. The real list has no missing
  subspecialty, so the study's results aren't affected and the plan is unchanged.
- Implementation fix, December 26, 2026: `log_table()` passed the tibble print
  arguments `n` and `width` to `print()`. When the object was a base data.frame,
  as `DBI::dbGetQuery()` returns, `print.data.frame` forwarded them to
  `print.default`, where `n` partial-matched `na.print` and raised "invalid
  'na.print' specification". This stopped `run_study.R check` while printing the
  source counts. `log_table()` now converts its input with `tibble::as_tibble()`
  before printing, preserving contents, column types, column order and missing
  values. Regression tests in `tests/testthat/test-log-table.R` cover both input
  classes, missing values and zero-row inputs. Printing only; no analytical
  definition, linkage rule, eligibility criterion, threshold or database content
  was changed, and the study protocol is unchanged.
- Addendum 1, December 26, 2026, written after the main result was seen: Table 1, the
  Figure 1 numbers, the planned secondary analyses and eight exploratory ones, in
  `run_added.R`. The main analysis isn't changed, and the added step stops unless it
  first repeats the locked main result. Two planned analyses still wait: the other
  drugs, and the protocol's own comparison.
- Code fix, December 26, 2026, before any added result: in Table 1, a trait that was
  the same for every invented doctor got a standardized difference made of rounding
  noise on the Mac. Such a trait now gets zero. No definition changed.
- Addendum 2, December 26, 2026, written after all results above were seen: three
  exploratory analyses, in `run_second.R`. Not yet run on the real files.
- Addendum 3, December 26, 2026, written after the main result and Addendum 1 were seen
  and before any Addendum 2 result: one exploratory question, in `run_third.R`. Not yet
  run on the real files.
- More reuse, December 26, 2026, after Addendum 1 ran: five statements copied from the
  coi scripts replaced this study's own versions of the same steps. On 1,500 invented
  doctors every record and all 18 tables of the three programs came out identical to
  the earlier code's. No definition changed. Not yet run on the real files.
- Addenda 2 and 3 ran on the real files on December 26, 2026.
- Addendum 4, December 28, 2026, written after all results above were seen: four parts,
  in `run_fourth.R`. Parts 3 and 4 were planned in version 1.0. `stack_comparisons()`,
  `load_prescriber()` and `find_study_databases()` got an optional argument or column
  for it, and their answers without it are the same. Run on the real files
  on December 28, 2026: 461 of 461 checks passed, the main result was repeated exactly,
  and the seven tables are in `tables_fourth/`. The main result stays descriptive only.
- Addendum 5, December 28, 2026, written after all results above were seen: the update
  with 2023 and 2024, in `run_fifth.R`. `estimate_long_trend()`, `estimate_later_paid()`
  and `estimate_trend_removed()` got optional arguments for the years, and their answers
  without them are the same. Run on the real files on December 28, 2026: 539 of 539
  checks passed, both locks gave the main result again, and the six tables are in
  `tables_fifth/`. The update is descriptive only; the new years alone are a pilot.
- Urologist count, December 28, 2026, in `run_urologists.R`. New files only, apart from
  the test helper. Run on the real files on December 28, 2026: 588 of 588 checks
  passed, both OBGYN group sizes matched the locked ones, and the four tables are in
  `tables_urologists/`: 985 newly paid and 2,106 comparison urologists.
- Addendum 7, December 28, 2026, written after all results above were seen: two
  descriptions, in `run_seventh.R`. New files only. Run on the real files on December
  28, 2026: 687 of 687 checks passed, the main result came out the same, and the three
  tables are in `tables_seventh/`. The district list has no district for Alaska,
  Delaware, Idaho, Maine, Montana or Wyoming, so doctors there have none.
- Addendum 8, December 29, 2026, written after all results above were seen: the chance of
  prescribing more after a payment, and four other parts, in `run_eighth.R`. New files
  only. Not yet run on the real files.
- Every fixed number is in `R/study_settings.R`. The update's last years are in
  `R/update_years.R`. Don't change one without a dated entry in the plan's version log.
- For the false test, a payment that names no product doesn't count as a payment
  about another drug. The plan didn't spell this out.
