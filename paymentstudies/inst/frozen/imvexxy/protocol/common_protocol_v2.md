# Common protocol for payments and prescribing studies, version 2

Frozen December 28, 2026, 22:30 EST

### The question

- After an OBGYN's first industry payment that names the drug, is the doctor more likely to have at least 11 Medicare Part D claims for it in the next calendar year, compared with similar OBGYNs not paid about it?
- The answer is an association. The files can't show that a payment caused prescribing

### Who is studied

- An OBGYN is a doctor whose specialty in Medicare's 2013 or 2014 Part D files is one of: Obstetrics/Gynecology, Gynecological/Oncology, Obstetrics & Gynecology, Gynecological Oncology. No other list lets a doctor in
- The 2022 list of OBGYNs gives subspecialty and gender only. It was made after most of the years studied, so it is never needed for the answer. A doctor it lacks keeps an unknown subspecialty and gender. Not being listed never makes a doctor a generalist. The share unknown is reported for paid and comparison doctors
- The drug file names the class. The doctors studied have a visible claim for it in the baseline years, unless the drug file says all active OBGYNs

### Payments and claims

- A payment counts when one of its product fields names the drug as the drug file spells it. The first one counts from January 2015, with none from August 2013 to December 2014
- Payments that name the drug alone, payments that name it with other products, other payments by the same company, and payments about other drugs of the class are counted and studied apart
- Medicare hides counts of 1 to 10 claims. A hidden count means 0 to 10 and is never read as none
- Nothing missing is filled in. An unknown subspecialty, gender or region is a group of its own. A doctor without a Part D row in a year that a comparison needs is left out of it, and counted as left out

### One main analysis for each drug

- The change from the year before the payment to the year after it, against doctors not yet paid by the end of the year after. Doctors must have a Part D row in each of these years
- Doubly robust difference in differences, adjusted for subspecialty, gender, region, and claims for the class and in all. Intervals at 95% from 1,000 samples of doctors, seed 20261225

### Checks on the real files before any answer

- The validate step runs after the choices are written down and before the full step, which refuses to start without it. It shows no prescribing in or after a payment year
- It must find: the same paid doctors and prescribers when they are counted a second way, no repeated doctor-years, and no visible count under 11 claims
- It asks for a closer look when: fewer than 99.9% of NPIs have a valid check digit, last names agree for fewer than 95% of linked doctors, fewer than 99% of payments fall in their own program year, more than 5% of the drug's payments look repeated, fewer than 95% come from the drug's own company, fewer than 90% of paid doctors are OBGYNs in the payment files too, or any payment names the drug only as a device
- It reports how many doctors were left out at each step and why, what is missing for paid and comparison doctors, and payments and prescribing before the first payment
- When a check leads to a change, the drug's choices get a new version with the reason before the full step

### Analyses beside the main one

- The earlier trend: the same doctors from two years before the payment to the year before
- Without anything from the 2022 list, and with unlisted doctors counted as generalists. Their unknown gender marks almost the same doctors, so the second one is also run with gender left out. The answer depends on the list if any of these changes sign, or moves by more than half of the main difference
- Generalists read by themselves, with and without the unlisted doctors
- Which way it runs: whether visible prescribing, and new visible prescribing, in one year goes with a first payment in the next, whether payments about other products come first, and the main analysis among doctors with no visible claim in the two years before. Here the claims adjusted for leave out the drug's own
- Named alone or with other products, the same company's other payments, payments about the rest of the class, and first payments from 2017 on with none in any earlier year
- The six sensitivity analyses of the mirabegron plan and its later additions. None of these replaces the main analysis, and their intervals aren't corrected for their number

### Several drugs

- The family is the main analysis of every drug tried, counted in protocol/drugs_tried.csv, with mirabegron and with drugs that gave no estimate
- Holm's method over that number, at 5% in all. A drug's result counts as a clear difference only when its corrected p value is under 0.05 and the earlier trend allows it
- A drug is added to the count before its choices are written down, and never taken off

### How an answer is read

- No estimate with fewer than 50 doctors on either side, or fewer than 50 who visibly prescribe the drug. A pilot with fewer than 200 newly paid doctors
- Descriptive only, if the earlier trend can't be checked, if its interval leaves out zero, or if it is over half the main difference
- "Associated with" or "followed by", never "caused"

### What is always reported

- Every estimate with its 95% interval and the number of doctors on each side. Never a p value or "significant" alone
- The doctors left out at each step, for paid and comparison doctors, and what is missing
- Groups of 1 to 10 doctors are put in words

### Changes

- What differs between drugs is in the drug's own file in drugs/, and nowhere else
- A change to this text makes a new version. Earlier versions of this text, of the code and of each drug's choices stay as they are

Fingerprint: f541e33377cabc074bb016c3ea0f0dcc
