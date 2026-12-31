# The numbers behind the figures

Group totals only: no names and no NPIs. The figures are drawn from these files, so they
can be redrawn without the source data. Files are for mirabegron unless they are in
`imvexxy/`.

| File | One row is | Drawn or used by |
|---|---|---|
| `study_flow.csv` | a step in choosing the doctors | `create_flow_diagram()` |
| `yearly_shares.csv` | a year before or after the first payment | `create_prescribing_over_time()` |
| `yearly_differences.csv` | the same, with paid and comparison doctors compared | `create_prescribing_over_time()` |
| `payments_by_year.csv` | a calendar year of payments | `create_payment_types_figure()` |
| `payment_types.csv` | a calendar year and type of payment | `create_payment_types_figure()` |
| `payment_versions.csv` | a version of the analysis | `create_additional_prescriptions()` |
| `hidden_counts.csv` | a way of filling in Medicare's hidden counts | `create_additional_prescriptions()` |
| `study_steps.csv` | a step of a rerun, for both studies | `list_study_steps()`, `rerun_study()` |
| `original_runs.csv` | a file name or program version of the original runs, where noted | `check_rerun_setup()` |
| `imvexxy/estimates.csv` | a main analysis | `create_imvexxy_figures()` |
| `imvexxy/added_estimates.csv` | an added analysis | `create_imvexxy_figures()` |
| `imvexxy/relative_size.csv` | the one comparison of observed with expected | `create_imvexxy_figures()` |

## Reading the columns

| Column | Meaning |
|---|---|
| `paid_...`, `comparison_...` | Doctors newly paid about the drug, and similar doctors not yet paid |
| `paid_before`, `paid_after`, `..._share` | Share of doctors with at least 11 claims that year for the drug, or for the outcome the row names. 0.17 is 17% |
| `crude_difference` | Change among paid doctors minus change among comparison doctors, not adjusted |
| `difference`, `low`, `high` | The adjusted difference and its 95% interval. 0.10 is 10 percentage points, except in `hidden_counts.csv`, where it is a number of claims |
| `joint_low`, `joint_high` | A wider interval that holds for all the years at once |
| `..._removed`, `yearly_drift` | The same after taking out the trend before the payment, and the size of that trend per year |
| `event_year` | Years from the first payment. 0 is the year of the payment |
| `payment_lower`, `_median`, `_upper` | Quartiles of a payment, in dollars |
| `per_doctor_lower`, `_median`, `_upper` | Quartiles of the number of payments to a doctor that year |
| `chance_paid`, `chance_unpaid` | Chance of the outcome if paid, and if not |

`../saved/` holds the main estimates of both studies, which a rerun is compared with.
