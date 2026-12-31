# Copy this file, name it after your drug and fill it in before you see any result.
# Every line is explained in R/choose_drug.R and in the guide.
choose_drug(
  drug_name = "Brand",                    # used in tables, figures and folders
  brand_names = c("brand"),               # every brand name
  generic_names = c("generic"),           # NULL counts the brand only
  sold_from = 2012,                       # year first sold in the United States
  covered_from = NULL,                    # first Medicare Part D year, if later
  generic_from = NULL,                    # year a generic arrived
  class_label = "bladder drug",           # singular
  class_drugs = bladder_drug_names(),     # the other drugs in the class
  drug_in_class = TRUE,
  study_group = "class prescribers",      # or "all active"
  protocol = "common",                    # the frozen rules in protocol/
  maker_names = NULL,                     # the company, as payments spell it: "pfizer"
  baseline_years = NULL,                  # NULL: 2013 and 2014, or the two before a launch
  payment_years = NULL,                   # NULL works them out
  last_year = 2022,                       # 2024 needs the two later files
  related_drug = NULL,                    # such as c(Vesicare = "vesicare")
  control_drug = c(Nitrofurantoin = "nitrofurantoin"),
  leave_out_names = character(),          # other products that contain the name
  payment_must_say = NULL,                # such as c(premarin = "vag|cream")
  ndc_codes = NULL,                       # labeler and product, such as "50261-104"
  match_names = "whole names",
  count_combinations = FALSE,
  reason = "Why this drug, in a sentence"
)
