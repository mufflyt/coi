# Industry payments and prescribing by OBGYNs

Do obstetrician-gynecologists (OBGYNs) prescribe a drug more after a drug company pays them
in connection with it? This repository holds the code for that question. It links two
public Medicare sources: Open Payments, which lists what companies pay doctors, and Part D,
which counts the prescriptions doctors write.

Muffly, Archer, Guido, Ferber, Schwarz

## What is here

There are two generations of work. **For anything new, start with `paymentstudies`.**

| Folder | What it is | State |
|---|---|---|
| [`paymentstudies`](paymentstudies) | R package for two later studies: first payments about mirabegron (Myrbetriq) and about Imvexxy | Current, with automatic tests |
| [`Code`](Code) | The original study's scripts: eight drug classes, starting with 2013 data | Kept for the record |
| [`Pharma_influence`](Pharma_influence) | Another 2020 version of those scripts, with the missing-data work, demographics and manuscript tables | Kept for the record |
| [`Reference_Data`](Reference_Data), `Payment_Class.csv` | States by ACOG district, and the drugs in each class | Used by the original study |
| [`Protocol`](Protocol) | The approved research proposal | |
| [`docs/original-readme.md`](docs/original-readme.md) | The first README: working notes and code fragments | Not results |
| `zzDeprecated`, files starting with `_del_` | Replaced scripts | Not used |

## Try it

This runs the mirabegron study on invented doctors, so it needs no data files. It takes a
few minutes. In R 4.3 or later:

```r
install.packages("remotes")
remotes::install_github("mufflyt/coi", subdir = "paymentstudies")

library(paymentstudies)
practice <- create_practice_files("mirabegron", "practice")
rerun_study("mirabegron", practice$reference_path, practice$link_paths,
            practice$database_paths, "practice/rerun", samples = 8,
            smallest_database_bytes = 1000)
```

The numbers it gives are made up. The
[package README](paymentstudies/README.md) explains how to rerun a study on the real files,
draw the figures and run the tests.

## How the two generations differ

| | Original study | `paymentstudies` |
|---|---|---|
| Question | Do doctors who were paid more prescribe more? | Does prescribing change after a **first** payment? |
| Drugs | Eight classes | Mirabegron, Imvexxy |
| Compares | Doctors by dollars received | Newly paid doctors with similar doctors not yet paid, before and after |
| Method | Bayesian Poisson model (`MCMCglmm`) | Difference-in-differences, with bootstrap intervals |
| Can be rerun from here | No: the paths point to the authors' own computers | Yes, given the source files |

## The data

No source file is included. Most are public:

| Source | Used for |
|---|---|
| [Open Payments](https://openpaymentsdata.cms.gov/) | Payments to doctors, from August 2013 |
| [Medicare Part D Prescribers, by Provider and Drug](https://data.cms.gov/provider-summary-by-type-of-service/medicare-part-d-prescribers/medicare-part-d-prescribers-by-provider-and-drug) | Claims for each doctor, drug and year |
| [NPPES](https://download.cms.gov/nppes/NPI_Files.html) | Matching doctors to their NPI, the national ID number |
| [Doctors and Clinicians](https://data.cms.gov/provider-data/dataset/mj5m-pzi6), formerly Physician Compare | Matching and demographics |

The studies also use a list of OBGYNs compiled by hand, which is private. The exact files a
rerun needs are in the [package README](paymentstudies/README.md#the-files-a-rerun-needs).

## Before you read any result

- **An association only.** These studies can't show that a payment caused a prescription.
  Companies may choose doctors who were already prescribing more.
- **Small counts are hidden.** Medicare leaves out any drug a doctor had 10 or fewer claims
  for in a year. A missing row means "0 to 10", not "none".
- **Medicare Part D only.** Prescriptions paid for in other ways aren't counted, which
  matters for the younger patients many OBGYNs see.
- **Early payments have no NPI.** Open Payments files for 2013 and 2014 don't carry it, so
  those payments are linked through CMS's profile ID.

## Questions and changes

Open an [issue](https://github.com/mufflyt/coi/issues). Changes go through a pull request
into `master`. The code in `paymentstudies/inst/frozen` is what produced the studies'
results, so don't edit it: a test fails if a line changes.

No license has been chosen yet, so ask before reusing the code.
