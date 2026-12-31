# Picked by Tyler on December 28, 2026, after Estring stopped, under the same nine
# safeguards. The FDA approved it in May 2018, and it was sold from July 2018. In May
# 2018 Medicare also began to allow Part D plans to cover drugs for painful sex after
# menopause. TherapeuticsMD sold it until December 30, 2022, and Mayne Pharma since. Both
# also sell Bijuva, Annovera and prescription prenatal vitamins, which are not vaginal
# estrogens. The first generic was approved in December 2025, after the last year read.
# The list of candidate drugs shows its first payments in 2019 and none in 2018. A company
# with a first covered product gets some months before it must report, which may be why. A
# "first" payment in 2019 can therefore follow one that was never listed. The count of
# December 29 shows none after 2022 either, when Mayne Pharma took over, so the payment
# years end there. It also shows that every payment of 2019 named it alone, 37% in 2020
# and about 1% after that. The rest nearly all add Annovera or Bijuva. So what follows a
# first payment, above all in 2021 and 2022, can't be credited to Imvexxy alone, and
# doctors first paid about it alone in 2019 or 2020 get an analysis of their own.
# Only the brand counts, because Medicare lists the generic name, estradiol, for pills,
# patches and creams too. "pvc" is how Pfizer's payments write Premarin Vaginal Cream.
choose_drug(
  drug_name = "Imvexxy",
  brand_names = "imvexxy",
  generic_names = NULL,
  sold_from = 2018,
  class_label = "vaginal estrogen",
  class_drugs = c("estrace", "estring", "vagifem", "yuvafem", "premarin", "pvc"),
  protocol = "common",
  maker_names = c("therapeuticsmd", "vitamedmd", "mayne pharma"),
  ndc_codes = c("50261-104", "50261-110"),
  baseline_years = 2016:2017,
  payment_years = 2019:2022,
  named_alone_years = 2019:2020,
  last_year = 2024,
  reason = "A brand sold from 2018 by a small company, prescribed through Medicare"
)
