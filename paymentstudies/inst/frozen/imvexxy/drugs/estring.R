# Stopped before any answer, on December 28, 2026. studies/estring/stopped.md says why.
# "pvc" is how Pfizer's payments write Premarin Vaginal Cream. It was found in the last
# checks, so the choices written down (versions 1 to 4) don't have it.
#
# Picked by Tyler on December 28, 2026, with nine safeguards set the same day before any
# effect estimate was seen. Only the brand counts, because Medicare lists the generic
# name, estradiol, for pills, patches and creams too. The common protocol says who is an
# OBGYN (Medicare's specialty alone) and keeps unlisted doctors unknown.
choose_drug(
  drug_name = "Estring",
  brand_names = "estring",
  generic_names = NULL,
  sold_from = 1996,
  class_label = "vaginal estrogen",
  class_drugs = c("estrace", "vagifem", "yuvafem", "imvexxy", "premarin", "pvc"),
  protocol = "common",
  maker_names = "pfizer",
  payment_years = 2015:2021,
  related_drug = c(Premarin = "premarin", Premarin = "pvc"),
  reason = "Many OBGYNs were paid about it and prescribe it through Medicare"
)
