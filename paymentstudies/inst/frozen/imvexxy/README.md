# The payments study, for any drug

You pick a drug, and these functions repeat the mirabegron study with it: after an
OBGYN's first industry payment about the drug, is the doctor more likely to prescribe
it in the next calendar year than similar OBGYNs not paid about it?

This is version 6, of December 29, 2026. Versions 1 to 5 are kept as they were, and
nothing here was written over them. Version 5 brought limits that end a study before its
answer, doctors described in the years before a late launch, and the Imvexxy study.
Version 6 ends its payment years at 2022 and looks apart at doctors first paid about it
alone (`named_alone_years`). The protocol and its limits didn't change. The Estring
study was stopped before any answer, and `studies/estring/stopped.md` says why.

**New studies follow one frozen protocol**, `protocol/common_protocol_v3.md`: Medicare's
specialty alone says who is an OBGYN, a doctor missing from the 2022 list stays unknown
and never becomes a generalist, and the real files are checked before any answer. What
differs between drugs is in one short file in `drugs/`.

For mirabegron the functions still give the same tables as the locked study, on the
invented doctors that the tests use. Passing tests show what the code does. They don't
show that the real files are right, and that is what `validate` is for. On December 28,
2026 the main step also gave the locked mirabegron result on the real files. **The added analyses haven't been run there with these
functions yet.** The locked mirabegron folder isn't changed or needed.

## Try it

```r
source("load_functions.R")                                    # from this folder

vesicare <- ready_made_drug("solifenacin", protocol = "common") # 1. pick
run_drug_study(vesicare, step = "check", link_paths = links)   # 2. look at names
write_study_choices(vesicare,                                  # 3. write it down
                    already_known = "The mirabegron result")
run_drug_study(vesicare, step = "trial", link_paths = links)   # 4. rehearse
run_drug_study(vesicare, step = "validate", link_paths = links) # 5. the real files
run_drug_study(vesicare, step = "full",  link_paths = links)   # 6. the answer
draw_drug_figures("studies/vesicare/tables", "Vesicare")       # 7. figures
```

`links` holds the two files that pair profile IDs with NPIs, in the same order as in
the mirabegron runs. The database settings of those runs still work.

The same steps from the command line:

```
Rscript run_drug.R check drugs/vesicare.R <link files>
Rscript run_drug.R payments drugs/vesicare.R <link files>
Rscript run_drug.R write drugs/vesicare.R "The mirabegron result"
Rscript run_drug.R trial drugs/vesicare.R <link files>
Rscript run_drug.R validate drugs/vesicare.R <link files>
Rscript run_drug.R full  drugs/vesicare.R <link files>
```

- **check** shows which product names count as the drug, and payments and prescribers
  by year, never put together. It says nothing about the answer.
- **write** saves your choices with the date. The full step won't start without it, and
  stops if the drug changed afterwards. A change needs a reason, and both versions stay.
- **payments** counts the payments that name the drug alone and what the others name
  beside it, by year. It is short and reads no prescribing of the drug.
- **trial** sends random doctors through every analysis and shows no result.
- **validate** asks whether the real files can be trusted for this drug. See below. Read
  its tables before you go on. The full step won't start without them.
- **full** runs the stop checks, then the main analysis, the earlier trend, the
  sensitivity analyses and everything added in Addenda 1 to 4. `main` in its place runs
  only the first three.

## The real-data checks

`validate` writes to `studies/<drug>/validation/`. It reads prescribing after a payment
once, as one number for paid and comparison doctors together.

| Table | What it answers |
|---|---|
| `validity_checks` | Do the counts hold when made a second way? Are NPIs valid, do last names agree, do payments repeat, was the drug ever filed as a device? |
| `go_or_stop` | Is there enough to answer the question? Overlap, earlier contact, size and power. See below |
| `payment_kinds`, `named_together`, `payment_makers` | Which payments name this drug alone, which name it with others, and which are the company's other payments |
| `product_codes`, `names_beside_code` | With `ndc_codes`: do name and national drug code agree, and what do payments with the drug's code call it? |
| `claim_kinds`, `class_names` | Whose claims are for this drug, and which names make up its class |
| `subspecialty_groups`, `missing_facts`, `missing_payment_facts` | How common an unknown subspecialty is, and what else is missing |
| `payment_timing`, `before_first_payment` | When first payments came, and which payments and prescribing came before them |
| `reconciliation`, `cohort_attrition`, `kept_by_year` | From the earlier rule's count to the main analysis, with a reason for everyone left out |

### Go or stop

| The study stops when | It is read with care when |
|---|---|
| under 50% of newly paid doctors have first payments that name the drug alone | 50% to under 80% do |
| over 50% had another payment from the same company the year before | over 25% did |
| fewer than 200 newly paid doctors are kept | |
| fewer than 100 doctors on both sides together visibly prescribe it the year after | |
| the smallest difference it could find is larger than the share who prescribe it | |

The limits were fixed after Estring stopped and before any other count for Imvexxy than two
totals. Changing one makes a new protocol version.

A check that says "stop" keeps the full step from starting. "look closer" is for you to
judge, and its limit was fixed in the protocol.

## Beside the main analysis

- `list_sensitivity`: the answer without anything from the 2022 list, and with unlisted
  doctors as generalists, as the mirabegron plan had it. That second one hardly changes
  the model, because gender is unknown for the same doctors, so it is run once more with
  gender left out. Generalists are also read by themselves, with and without the unlisted.
- `reverse_direction`: whether visible prescribing goes with a first payment a year later.
- `definitions`: named alone or with others, doctors new to the company, the same company's
  other payments, the rest of the class, and first payments from 2017 on.

All have the difference, its 95% interval and the number of doctors. Only the main
analysis enters the correction for the number of drugs tried.

## Pick a drug

### Ready made
`ready_made_drug()` knows six, as the mirabegron plan defines them: `"mirabegron"`,
`"solifenacin"` (Vesicare), `"vibegron"` (Gemtesa), `"ospemifene"` (Osphena),
`"prasterone"` (Intrarosa) and `"vaginal estrogens"`.

### Your own
Copy `drugs/new_drug_template.R`, or call `choose_drug()`. Three examples show the
choices that matter. Check the years and class for a real study. They're here to show
the form.

**A new drug.** Launched in 2023, so it needs the 2023 and 2024 Medicare files.

```r
veozah <- choose_drug(
  drug_name = "Veozah", brand_names = "veozah", generic_names = "fezolinetant",
  sold_from = 2023, last_year = 2024,
  class_label = "menopause hormone",
  class_drugs = c("premarin", "prempro", "estradiol", "activella", "climara"),
  drug_in_class = FALSE,          # the class only decides who is studied
  baseline_years = 2021:2022,
  reason = "A non-hormonal drug sold to the doctors who write hormones")
#> First payments counted: 2023
#> The earlier trend can't be checked in these years, so any answer will be
#> descriptive only
```

**An older brand with a generic.** The years stop before the generic arrives, because a
claim for the generic can't be told from the brand's effect.

```r
vesicare <- choose_drug(
  drug_name = "Vesicare", brand_names = "vesicare", generic_names = "solifenacin",
  sold_from = 2005, generic_from = 2019,
  class_label = "bladder drug", class_drugs = bladder_drug_names(),
  related_drug = c(Myrbetriq = "myrbetriq", Myrbetriq = "mirabegron"),
  reason = "Does the pattern hold for an older brand?")
#> First payments counted: 2015 to 2017
```

**One form of a brand.** Payments for the tablet shouldn't count.

```r
premarin_cream <- choose_drug(
  drug_name = "Premarin cream", brand_names = "premarin", generic_names = NULL,
  payment_must_say = c(premarin = "vag|cream"),
  sold_from = 1978, study_group = "all active",
  class_label = "vaginal estrogen",
  class_drugs = c("estrace", "estring", "vagifem", "yuvafem", "imvexxy"),
  reason = "Only the cream")
```

This rule reads payments only. Medicare's file has no dose form, so claims for the
tablet and the cream still count together unless the brand name itself tells them apart.

### What to decide
- **Names:** every brand and generic. The check step lists near misses it didn't count.
- **Who is studied:** `baseline_years` say who is an OBGYN and who prescribes the class.
  Left out, they are 2013 and 2014, or the last two years before a launch after 2015.
- **Years:** `sold_from`, `covered_from` if Medicare covered it later, `generic_from`.
- **Class:** the drugs a prescriber of this one would also write. It decides who is
  studied. With no sensible class, use `study_group = "all active"`.
- **Product codes:** `ndc_codes`, the labeler and product parts of the national drug code
  (`"50261-104"`). A check only: payments still count by name, and Medicare's file of claims
  by drug has no such code.
- **Years it was named alone:** `named_alone_years`, when later payments name other
  products too. Doctors first paid about it alone then get their own analysis, and
  `kept_named_alone` shows how many there are and what a study of them could find.
- **The company:** `maker_names`, as the payment files spell it, to tell payments about
  this drug from the company's other ones.
- **The protocol:** leave `protocol = "common"`. `"mirabegron plan"` keeps the rules of
  the locked study, where the 2022 list lets doctors in and an unlisted one counts as a
  generalist. The choices file names every rule you change.
- **Combinations:** a product that holds the drug and another one doesn't count unless
  `count_combinations = TRUE`.

## Which drugs could your files support?

- **Now:** a drug OBGYNs prescribe through Medicare Part D with first payments in 2015
  to 2021. The files hold payments for 2013 to 2024 and Part D by drug for 2013 to 2022,
  for every drug.
- **With the 2023 and 2024 Medicare files:** Gemtesa beyond its first year, and drugs
  launched after 2021.
- **Poor fit:** drugs given in the office and billed to Part B, over-the-counter drugs, and
  drugs whose users are mostly under 65, such as birth control. The Medicare files show
  few or none of their prescriptions.

`list_candidate_drugs()` lists the real ones, with the number of OBGYNs paid and the
number prescribing, each counted apart:

```
Rscript list_candidates.R <link files>
```

It lists brands with at least 200 OBGYNs paid. The study calls anything smaller a pilot
and draws no conclusion.

## Write the choices down first

The mirabegron plan was locked before its results. A new drug is picked after them, so:

- Settle the names, years and class, and run `write`, before the full step.
- Say in it what was already known. The added analyses were chosen after the mirabegron
  results, and the file says so by itself.
- Add the drug to `protocol/drugs_tried.csv` first, and never take one off.
  `compare_drugs()` puts the drugs side by side and corrects the p values for the number
  on that list (Holm):

```r
compare_drugs(c(Vesicare = "studies/vesicare/tables",
                Gemtesa  = "studies/gemtesa/tables"))
```

## When it stops or gives no number

| What happens | Why |
|---|---|
| No payment names the drug | The names don't match the files, or nobody was paid |
| No payment year can be read | Launched too late, or its generic came too early |
| Needs the 2023 and 2024 files | Set `DRUG_STUDY_PARTD_LATER_DUCKDB`, or use `last_year = 2022` |
| "Pilot estimate" | Fewer than 200 newly paid doctors |
| No estimate | Fewer than 50 doctors on a side, or fewer than 50 who visibly prescribe it |
| Blank bending or slope | The dollar amounts, or the numbers of payments, differ too little to show one |
| "Descriptive only" | Paid doctors were already pulling ahead, or that can't be checked |
| "Go or stop: ..." | The real files can't answer the question for this drug. See `go_or_stop.csv` |
| "Run the validate step first" | The common protocol wants the real-data checks before any answer |
| Choices no longer match | The drug changed after they were written down. Give a reason |

Medicare hides counts of 1 to 10. They're never read as zero, and no table shows a group
of 1 to 10 doctors. An answer is an association. It never shows that a payment caused
prescribing.

## Set up

- Copy `inputs/obgyn_reference_list.csv` from a mirabegron folder. It holds NPIs, so it
  isn't in this folder. Keep it off GitHub.
- R packages: the same as the mirabegron study. The figures also need ggplot2.
- `Rscript run_tests.R` runs all the tests on invented doctors in a few minutes.
- The full step resamples the doctors 1,000 times for every estimate, so it can take
  hours on the real files. `main` is much shorter. Set `DRUG_STUDY_WORKERS=6` to share
  the samples among six processors. The answer is the same with any number.

## What's in the folder

- `R/` the functions, `existing/` five files copied unchanged from the mirabegron study
  (`coi_sql.R` holds statements from Joe Guido's coi code)
- `drugs/` one short file for each drug, and a template
- `protocol/` the frozen protocol and the list of drugs tried
- `tests/` the tests. `locked_answers/` holds what the locked code gives on the same
  invented doctors, and `make_locked_answers.R` makes it again
- `studies/` appears when you run something: each drug's choices, tables and figures
