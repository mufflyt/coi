# The original study's scripts

These scripts match OBGYNs to their payments and prescriptions, then model eight drug
classes. They were written in 2019 to 2021 for R 3.6.

**They won't run as they are.** They read and write files under
`~/Dropbox/Pharma_Influence/`, which isn't public, and two steps were done by hand in Excel.
Read them to see how the original data were built. For code that can be rerun, use
[`paymentstudies`](../paymentstudies).

## The steps, in order

| Step | Script | What it does | Main output |
|---|---|---|---|
| 1.1 | `1_1_pulling_all_scrapes_together R1.R` | Joins the web-search lists of OBGYNs | `GOBA_all_a_dataframes.csv` |
| 1.2 | `1_2_GOBA_Prep.R` | Splits names into parts, adds the ACOG district | `GOBA_all_a_dataframes_1.csv` |
| 1.3 | `1_3_Match_GOBA_NPPES (Filt).R` | Matches that list to NPIs, among OBGYN specialties only | `GOBA_Match_ALL.csv` |
| By hand | Excel, Fuzzy Lookup add-in | Matches names that are close but not the same | `Fuzzy_R1.csv` |
| 1.4 | `1_4_Match_GOBA_NPPES (UnFilt).R` | Adds the hand matches, then tries all specialties | `GOBA_Match_ALL_1.csv` |
| 2 | `2_Match_OP_NPPES_PCND.R` | Matches Open Payments profiles to NPIs by name and address | `StudyGroup.csv` |
| By hand | Excel, Fuzzy Lookup add-in | The same for the profiles left over | `StudyGroup_fuzzy.csv` |
| 3.1 | `3_1_Load_Data.R` | Loads payments and prescriptions for the matched doctors | `StudyGroup_Final.csv`, `prescriber.csv`, `paymentSummary.csv` |
| 3.2 | `3_2_Buld_Output R1.R` | Adds the drug classes, one row for each doctor and year | one `class_*.csv` for each class |
| 4.1 | `4_1_Table_1.R` | Doctors' characteristics | `T1.csv` |
| 4.2 | `4_2_Table_2.R` | Payments by category | `T2.csv`, `AllPaymentData.csv` |
| 4.3 | `4_3_Table_3.R` | Median and quartiles of payments for each drug | `T3.csv` |
| 4.4 | `4_4_OutputForStats.R` | Files for the statisticians | `.rds` files |
| 5 | `Model all classes 2020.01.30.R` | Poisson model of prescriptions on cumulative payments, by class | model files |

Two scripts belong to the **2021 update**, which matched newer Open Payments and NPPES
files: `2.1_Match_OP_NPPES.R`, and `2.1_Match_OP_NPPES R1 (second pass no city).R`, which
also has a second pass that ignores the city. The second one has a syntax error, so R can't
run it as it is.

The rest are helpers and early drafts: `API access for NPPES.R` looks up NPIs online,
`addNPI R2.R` and `pharma_influence_6_*.R` came before the numbered steps, and
`fuzzy_matching (1).R` tries out name matching on lists of residents, not on this study's
doctors. Files that start with `_del_` were replaced.

## Names you will meet

| Name | Meaning |
|---|---|
| NPI | A doctor's national ID number |
| PPI | The Open Payments profile ID. It isn't an NPI |
| OP | Open Payments |
| PCND | Physician Compare National Downloadable File |
| NPPES | The national registry of NPIs. `NOD` is its OBGYN part |
| GOBA | The list of OBGYNs built from web searches |
| `Pre_...`, `Pay_...` | In the `class_*.csv` files, prescriptions and payments for one drug |
| `Cpay` | Cumulative payments, in the model |

The drugs in each class are in [`Payment_Class.csv`](../Payment_Class.csv). Two of the
authors chose them for common use, high cost, and a cheaper drug that works about as well.
More detail on each script is in the [old README](../docs/original-readme.md).
