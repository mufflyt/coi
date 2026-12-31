# Guide to the folders and loose files

The [main README](../README.md) says what the project is. This page explains the files that
don't explain themselves.

## Guides in this repository

| To learn about | Read |
|---|---|
| Rerunning the mirabegron and Imvexxy studies | [`paymentstudies/README.md`](../paymentstudies/README.md) |
| The numbers behind the figures, column by column | [`paymentstudies/inst/extdata/README.md`](../paymentstudies/inst/extdata/README.md) |
| The studies' own code, plans and protocols | [`paymentstudies/inst/frozen/README.md`](../paymentstudies/inst/frozen/README.md) |
| The original study's scripts, in order | [`Code/README.md`](../Code/README.md) |
| The other 2020 version of those scripts | [`Pharma_influence/README.md`](../Pharma_influence/README.md) |
| The first README, with the authors' working notes | [`original-readme.md`](original-readme.md) |

## Loose files

| File | What it holds |
|---|---|
| [`Payment_Class.csv`](../Payment_Class.csv) | 77 drug names as Open Payments spells them, each with its drug and one of the eight classes |
| `Payments_summary_class.xlsx` | Workbook used to choose the drugs: payments by drug and by company, and days of drug supplied. No script here reads it |
| `studygroupR2.csv` | Column names only (`NPI`, `PPI`), no doctors |
| [`Reference_Data/Crosswalk_ACOG_Districts.csv`](../Reference_Data/Crosswalk_ACOG_Districts.csv) | ACOG district of 46 places: 44 states, the District of Columbia and Puerto Rico. Alaska, Delaware, Idaho, Maine, Montana and Wyoming are missing. No script here reads it |
| `Pharma_influence/npi_with_demos.csv`, `npi_miss_demos.csv` | NPIs of the 11,709 doctors with demographics (`ind` is 1) and the 11,450 without (`ind` is 0) |
| `Pharma_influence/taxonomy.csv` | The 14 specialty codes that count as OBGYN in NPPES |
| `Pharma_influence/Medicare Part D data/` | Medicare's own methods document and questions and answers for the Part D files |
| [`Protocol/`](../Protocol) | The approved resident research proposal |
| `zzDeprecated/` | One replaced matching script |

The two PDFs in the main folder are published papers that the authors drew on: one on
industry payments and costly drugs (*BMC Health Services Research*), one on payments and
brand-name statins in Massachusetts.

## Images

All five come from the original study. None shows a result to rely on.

| Image | What it shows |
|---|---|
| [`op plus MPUPS.png`](../Images/op%20plus%20MPUPS.png) | How the two sources are joined, with an invented Dr. Alpha. The two examples at the top are swapped: the prescribing one belongs over Medicare, and the payments one over Open Payments |
| [`Flow chart.png`](../Images/Flow%20chart.png) | Template of a flow chart. The counts are still "x,xxx" |
| [`fixed effects trace plot anti-infective.png`](../Images/fixed%20effects%20trace%20plot%20anti-infective.png), [`random effects trace plot of anti_inf_VCV.png`](../Images/random%20effects%20trace%20plot%20of%20anti_inf_VCV.png) | Checks of whether the model settled, for the anti-infective class |
| [`tinidazole.png`](../Images/tinidazole.png) | An unlabeled test plot of the anti-infective model against payments |
