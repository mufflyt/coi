# Statements copied word for word from mufflyt/coi, the "Docs for Dollars" code
# (Dropbox folder coi2 holds the same files). fit_coi_sql() puts today's table
# and column names in, so each change to an old statement is written out where it
# is used.
coi_sql <- list(
  # 3_1_Load_Data.R, line 40
  keep_study_prescribers = paste(
    "select Prescriber_13.* from Prescriber_13 join StudyGroup",
    "on Prescriber_13.NPI = StudyGroup.NPI"),
  # 3_1_Load_Data.R, line 75
  keep_study_payments = paste(
    "select OP_13.* from OP_13 join StudyGroup",
    "on OP_13.Physician_Profile_ID = StudyGroup.PPI"),
  # 3_2_Buld_Output R1.R, line 52
  add_payment_class = paste(
    "select PaySum.*, Payment_Class.Class, Payment_Class.Drug from PaySum",
    "left outer join Payment_Class on PaySum.DrugName = Payment_Class.DrugName"),
  # 3_2_Buld_Output R1.R, line 56
  add_prescription_class = paste(
    "select Prescriber.*, Prescription_Class.Class, Prescription_Class.Drug",
    "from Prescriber left outer join Prescription_Class",
    "on Prescriber.DrugName = Prescription_Class.DrugName"),
  # 4_3_Table_3.R, line 23
  combine_payments = paste(
    " select PPI, Class, Drug, sum(TotalPay) as \"TotalPay\"",
    "from PaySum group by PPI, Class, Drug")
)
