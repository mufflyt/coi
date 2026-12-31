# Pharma_influence

The 2020 version of this project's code, from
[mufflyt/Pharma_influence](https://github.com/mufflyt/Pharma_influence), with its
history. It adds the missing-data, demographics and manuscript-table scripts. Files with
the same name in [`Code`](../Code) are different versions.

Left out, because the same file is already here: ten scripts that are in `Code` (some
with `_del_` in front of the name) and second copies of the two NPI lists.

Like `Code`, these scripts are kept for the record. Their paths point to the authors' own
drives, so they won't run as they are.

| Scripts | What they do |
|---|---|
| `0_` to `3_` | Prepare, match and load the data. The [steps in `Code`](../Code/README.md) are the later version |
| `Unfiltered_Match.R` | Tries again to match the payments still without an NPI, using every Part D prescriber |
| `Table1 R1.R`, `Table 2 R1.R`, `Table 3.R`, `OutputForStats.R` | Tables, and files for the statisticians |
| `Model exploring*.R` | First tries of the model, on one drug class |
| `Model all classes 2020.*.R` | The Poisson model for all eight classes |
| `Model with demos 2020.*.R` | The same with doctors' demographics |
| `Missingness analysis and MI 2020.08.04.R` | Who has missing demographics, and multiple imputation |
| `Model complete case and MI 2020.08.18.R` | The model on complete cases against imputed data |
| `Manuscript Tables*` | Tables for the manuscript. `Manuscript Tables.r` has a syntax error, so R can't run it as it is |

The data files in this folder are explained in the [guide to loose files](../docs/README.md#loose-files).
