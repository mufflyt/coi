# paymentstudies

One R package for both studies: mirabegron and Imvexxy. Each asks whether OBGYNs prescribe
a drug more after a first industry payment about it.

It does three things:

1. **Reruns a study** from the source files to the tables, with one command.
2. **Compares** the new tables with the saved ones, value by value.
3. **Draws the figures** of both studies.

The statistics are the studies' own. Their code is inside, unchanged, and a rerun stops if
a line of it was altered. The package holds group totals only, and no doctor's name or NPI.

**Where it stands, December 31, 2026:** both studies were rerun on the real files. All 99
saved tables came out the same: 47 for mirabegron and 52 for Imvexxy.

## Nearest prior work

- **The design.** Carey C, Lieber EMJ, Miller S. Drug firms' payments and physicians'
  prescribing behavior in Medicare Part D. *J Public Econ*. 2021;197:104402.
  [doi:10.1016/j.jpubeco.2021.104402](https://doi.org/10.1016/j.jpubeco.2021.104402).
  Follows prescribing around payments made in 2013 to 2015.
- **Mirabegron.** Modi PK, Wang Y, Kirk PS, Dupree JM, Singer EA, Chang SL. The receipt of
  industry payments is associated with prescribing promoted alpha-blockers and overactive
  bladder medications. *Urology*. 2018;117:50-56.
  [doi:10.1016/j.urology.2018.04.008](https://doi.org/10.1016/j.urology.2018.04.008).
  Compares paid with unpaid prescribers, mirabegron among the drugs.
- **Vibegron.** Polcari K, Hyman MJ, Skolarus TA, Sales AE, Meltzer DO, Modi PK. Industry
  payments for vibegron and prescribing patterns among urologic clinicians. *JAMA Health
  Forum*. 2023;4(12):e234020.
  [doi:10.1001/jamahealthforum.2023.4020](https://doi.org/10.1001/jamahealthforum.2023.4020).
  Cross-sectional, in urology practices.

## Install

From this folder, in R 4.3 or later:

```r
install.packages(c("assertthat", "DBI", "dplyr", "duckdb", "ggplot2", "patchwork",
                   "purrr", "ragg", "readr", "rlang", "scales", "stringr", "tibble",
                   "tidyr"))
install.packages(".", repos = NULL, type = "source")
```

## Try it without any real data

```r
library(paymentstudies)
practice <- create_practice_files("mirabegron", "practice")
rerun_study("mirabegron", practice$reference_path, practice$link_paths,
            practice$database_paths, "practice/rerun", samples = 8,
            smallest_database_bytes = 1000)
```

Every doctor in these files is invented. All nine mirabegron steps take a few minutes.

## Rerun a study on the real files

```r
files <- c(payments = "open_payments_merged_2013_2024.duckdb",
           partd = "medicare_partd_v12.duckdb",
           partd_later = "medicare_partd_2023_2024.duckdb")
links <- c("CMS_Open_Payments_Profile_Supplement.csv", "OP_Matched_smaller.csv")

check_rerun_setup("imvexxy", "obgyn_reference_list.csv", links, files)

imvexxy <- rerun_study("imvexxy", "obgyn_reference_list.csv", links, files,
                       output_folder = "rerun_imvexxy", workers = 6,
                       saved_folder = "myrbetriq_study/imvexxy_v6")
imvexxy$same_answers
```

For mirabegron, `saved_folder` is the folder `myrbetriq_study` itself. Without a
`saved_folder`, only the main estimates that come with the package are compared.

From a terminal: `Rscript rerun.R check imvexxy settings.csv`, then
`Rscript rerun.R run imvexxy settings.csv rerun_imvexxy`. Copy `settings_example.csv` and
put your own paths in it.

- **Time:** on the work Mac, Imvexxy took about an hour with six processors, and a
  mirabegron step up to about an hour.
- **After a stop:** run it again with `go_on = TRUE`, or `Rscript rerun.R go_on`.
  Finished steps are skipped.
- **What it leaves:** the folder `tables`, `run_record.csv` (R and package versions, every
  input with its size and fingerprint, seed, date) and `input_files.csv`.

## The files a rerun needs

| File | What it is | Where it comes from |
|---|---|---|
| open_payments_merged_2013_2024.duckdb | Open Payments, one table a year | openpaymentsdata.cms.gov |
| medicare_partd_v12.duckdb | Part D Prescribers by Provider and Drug, 2013 to 2022 | data.cms.gov |
| medicare_partd_2023_2024.duckdb | The same files for 2023 and 2024 | data.cms.gov |
| CMS_Open_Payments_Profile_Supplement.csv | Pairs profile IDs with NPIs | CMS |
| OP_Matched_smaller.csv | An earlier match by name and address | the earlier Docs for Dollars project |
| obgyn_reference_list.csv | The 2020 list of OBGYNs, compiled by hand search of physician websites | private, because it holds NPIs |

The link files go in this order, because the first one wins. The code and the older
documents call the list "the 2022 list". That year came from the email that carried it.

## Figures

```r
create_mirabegron_figures()   # Figures 1 to 4 of the paper
create_imvexxy_figures()      # the three Imvexxy figures
```

Each writes a PNG and a PDF of every figure. To draw a rerun's own Imvexxy figures, give
its folder: `create_imvexxy_figures("rerun_imvexxy/tables/tables")`.

## All the functions

| Function | What it does |
|---|---|
| `check_rerun_setup()` | Checks that this computer and these files can rerun a study |
| `list_study_steps()` | Lists a study's steps, in the order they run |
| `rerun_study()` | Runs the steps and saves the tables and a run record |
| `compare_with_saved()` | Compares new tables with the saved ones, value by value |
| `create_practice_files()` | Makes invented files to practice on |
| `create_mirabegron_figures()` | Draws Figures 1 to 4 of the paper, with the four functions below |
| `create_flow_diagram()` | Who was studied |
| `create_prescribing_over_time()` | Prescribing in the years around the first payment |
| `create_payment_types_figure()` | Payments by type and year |
| `create_additional_prescriptions()` | The additional prescriptions of each paid doctor |
| `create_imvexxy_figures()` | Draws the three Imvexxy figures |

Each has a help page, such as `?rerun_study`. The numbers behind the figures are explained
in [`inst/extdata`](inst/extdata/README.md), and the studies' own code in
[`inst/frozen`](inst/frozen/README.md).

## What used to stand in the way

| Problem | Now |
|---|---|
| The mirabegron tables came from nine scripts, run in order, in several folders | `rerun_study()` runs them in order |
| The package versions weren't written down | Each run records them, and the check compares R and duckdb with the original run where that was noted |
| The Medicare database that was used has another name than the code looks for | The files are named by you, and the check says which ones the original run used |
| A wrong path made DuckDB create an empty database | The check looks at size, tables and whether it opens, before anything runs |
| The same code got one fingerprint on the Mac and another one elsewhere | The files are put in one fixed order first |
| A person's own R settings could change the random numbers | Each step runs in a clean session with the random numbers fixed |
| Checking a rerun meant reading tables side by side | `compare_with_saved()` compares every value |
| The Imvexxy figures were a loose script | They are functions, with tests |

## Tests

`devtools::test()`, or `Rscript -e 'testthat::test_local()'`, on invented doctors only. The
folders `inst/frozen/mirabegron` and `inst/frozen/imvexxy` keep the studies' own tests too.
