# *******************************************************************************************************
# Program Name:                 cm_sdtmoak.R
# Project:                      TRA-025
# Purpose:                      Create SDTM Dataset of CM and SUPPCM using sdtm.oak - EXERCISES
# Original Author:              Bishwas Adhikari (linkedin.com/in/bishay971)
# Copyright:                    © 2025. Unauthorized distribution or reuse prohibited.
# Date Created:                 12/29/2026
# Parameters:                   NA
#
# Input:                        raw_cm dm
# Output:                       cm suppcm (QC against v_cm v_suppcm)
# Notes:                        Written with sdtm.oak 0.2.0
# Modifications:
#   Date        By             Changes
# **********  *************  *************************************
#
# ********************************************************************************************************/

# Task: create CM and SUPPCM from the raw dataset using the sdtm.oak package.
#
# Input datasets         : raw_cm, dm
# Final datasets (QC)    : v_cm, v_suppcm. Do not use them before Exercise 9.
# Datasets you create    : cm, suppcm
#
# sdtm.oak functions you will use
#   generate_oak_id_vars()  add the key variables oak_id, raw_source, patient_number
#   assign_no_ct()          copy a raw value as it is
#   assign_ct()             copy a raw value and map it to controlled terminology (CT)
#   hardcode_no_ct()        set a constant value
#   hardcode_ct()           set a constant value and map it to CT
#   assign_datetime()       convert a raw date/time to ISO 8601
#   condition_add()         apply a mapping only to records that meet a condition
#   derive_study_day()      derive the study day from a date and a reference date
#   derive_seq()            derive the sequence number
#   generate_sdtm_supp()    split a domain into the parent and SUPP-- datasets
#
# Two rules for the whole exercise
#   1. All variables come from raw_cm. Pipe your dataset into the next sdtm.oak function
#      and it becomes tgt_dat. The oak id variables keep the records together.
#   2. For constants, use raw_var = "SUBJECT". A raw_var that already exists in your
#      dataset, such as CMTRT, gives an error.
#
# Do the exercises in order. Each one uses the output of the one before.


# Setup -------------------------------------------------------------------

library(sdtm.oak)
library(dplyr)
library(labelled)
library(diffdf)

rsetup::get_data("cm")

# Controlled terminology for this study.
# In a real study you would read this from a file with read_ct_spec().
study_ct <- tribble(
  ~codelist_code, ~collected_value,  ~term_synonyms, ~term_value,
  # Unit
  "C71620",       "mL",              NA,             "mL",
  "C71620",       "Tablet",          NA,             "TABLET",
  # Frequency
  "C71113",       "X1 = once",       NA,             "ONCE",
  "C71113",       "QD = 1x per day", NA,             "QD",
  # Route of administration
  "C66729",       "Intravenous",     NA,             "INTRAVENOUS",
  "C66729",       "Oral",            NA,             "ORAL",
  # Relation to reference period
  "C66728",       "Ongoing",         NA,             "ONGOING",
  # Epoch
  "C99079",       "Screening",       NA,             "SCREENING",
  "C99079",       "Treatment",       NA,             "TREATMENT",
  "C99079",       "Follow-up",       NA,             "FOLLOW-UP"
)

# Variable order and labels of the final datasets
cm_labels <- list(
  STUDYID  = "Study Identifier",
  DOMAIN   = "Domain Abbreviation",
  USUBJID  = "Unique Subject Identifier",
  CMSEQ    = "Sequence Number",
  CMTRT    = "Reported Name of Drug, Med, or Therapy",
  CMCAT    = "Category for Medication",
  CMDOSE   = "Dose",
  CMDOSU   = "Dose Units",
  CMDOSFRQ = "Dose Frequency per Interval",
  CMROUTE  = "Route of Administration",
  CMSTDTC  = "Start Date/Time of Medication",
  CMENDTC  = "End Date/Time of Medication",
  CMSTDY   = "Study Day of Start of Medication",
  CMENDY   = "Study Day of End of Medication",
  EPOCH    = "Epoch",
  CMENRF   = "End Relative to Reference Period"
)

supp_labels <- list(
  STUDYID  = "Study Identifier",
  RDOMAIN  = "Related Domain Abbreviation",
  USUBJID  = "Unique Subject Identifier",
  IDVAR    = "Identifying Variable",
  IDVARVAL = "Identifying Variable Value",
  QNAM     = "Qualifier Variable Name",
  QLABEL   = "Qualifier Variable Label",
  QVAL     = "Data Value",
  QORIG    = "Origin",
  QEVAL    = "Evaluator"
)


# Exercise 1: Write a program to prepare the raw concomitant medication (CM) dataset for sdtm.oak. ----
#
# Input     : raw_cm
# Output    : raw_cm, with extra variables
# Functions : look_for(), generate_oak_id_vars(), filter(), mutate()
#
# Step 1.1  Explore raw_cm with look_for(). Find the raw variables for the medication
#           name, dose, unit, frequency, route, start date, end date and ongoing flag.
# Step 1.2  Add the oak id variables. Use "raw_cm" as raw_src.
# Step 1.3  Keep only the records where the medication name is not blank. You do not need
#           to drop any raw variables.
# Step 1.4  Copy CMROUTE to a new variable CMROUTE_RAW. Use CMROUTE_RAW in Exercise 3.
#           Reason: assign_ct() keeps a value that is already in the target variable.
#           If raw and target are both called CMROUTE, "Oral" is not mapped to "ORAL",
#           and you get no warning.
# Step 1.5  Print the number of records. Then count the records by unit, frequency and
#           route, and check that every raw value is in study_ct.
#
# Expected  : raw_cm has oak_id, raw_source and patient_number, and no blank CMTRT.

# Write your code here




# Exercise 2: Write a program to derive the topic and identifier variables. ----
#
# Variables : CMTRT, STUDYID, DOMAIN, USUBJID
# Input     : raw_cm
# Output    : cm_id
# Functions : assign_no_ct(), hardcode_no_ct(), mutate()
#
# Step 2.1  Map the topic variable CMTRT. This is the first mapping, so it has no tgt_dat.
# Step 2.2  Set the constants: STUDYID = "TRA-025", DOMAIN = "CM".
# Step 2.3  Create USUBJID as STUDYID and patient_number separated by "-".
# Step 2.4  Check that cm_id has the same number of records as raw_cm.
#
# Expected  : one record for each raw record. USUBJID looks like "TRA-025-1001-0001".

# Write your code here




# Exercise 3: Write a program to derive the category, dose, unit, frequency and route. ----
#
# Variables : CMCAT, CMDOSE, CMDOSU, CMDOSFRQ, CMROUTE
# Input     : cm_id, raw_cm, study_ct
# Output    : cm_dose
# Functions : assign_no_ct(), assign_ct(), mutate()
#
#   Variable    Rule                                       Codelist
#   CMCAT       folder name                                -
#   CMDOSE      dose, numeric                              -
#   CMDOSU      unit                                       C71620
#   CMDOSFRQ    frequency                                  C71113
#   CMROUTE     route, from the copy you made in step 1.4  C66729
#
# Step 3.1  Map CMCAT and CMDOSE without CT. Then convert CMDOSE to numeric.
# Step 3.2  Map CMDOSU, CMDOSFRQ and CMROUTE with CT.
# Step 3.3  Count the records by CMDOSU, CMDOSFRQ and CMROUTE.
#
# Expected  : CMDOSU is mL or TABLET, CMDOSFRQ is ONCE or QD, CMROUTE is INTRAVENOUS or
#             ORAL. There is no message about terms that could not be mapped.

# Write your code here




# Exercise 4: Write a program to derive the start date, end date and ongoing flag. ----
#
# Variables : CMSTDTC, CMENDTC, CMENRF
# Input     : cm_dose, raw_cm, study_ct
# Output    : cm_dates
# Functions : assign_datetime(), condition_add(), hardcode_ct()
#
# Step 4.1  Map CMSTDTC and CMENDTC in ISO 8601 format from the character versions of the
#           raw dates. Look at the raw values before you write the format. For example,
#           "18-01-2020" has the format "dd-mm-yyyy".
#           Unknown parts are collected as "UN" (day) and "UNK" (month). Read the raw_unk
#           argument in ?assign_datetime. Do you need to change it?
# Step 4.2  Set CMENRF only for records where the medication is ongoing. Use the collected
#           value "Ongoing" and codelist C66728.
# Step 4.3  Print the raw and derived dates side by side. Join by the oak id variables.
#
# Expected  : complete date          "07 Jan 2020"  gives  2020-01-07
#             unknown day            "UN Feb 2020"  gives  2020-02
#             unknown day and month  "UN UNK 2019"  gives  2019
#             CMENRF is "ONGOING" for ongoing records and missing for all others.

# Write your code here




# Exercise 5: Write a program to derive the study days and the sequence number. ----
#
# Variables : CMSTDY, CMENDY, CMSEQ
# Input     : cm_dates, dm
# Output    : cm_days
# Functions : derive_study_day(), left_join(), derive_seq()
#
# Step 5.1  Derive CMSTDY and CMENDY with RFSTDTC as the reference date. Save them in a
#           separate dataset cm_dy with the oak id variables and the two study days only.
#           Reason: derive_study_day() converts the date variable to an R date. A partial
#           date such as "2019" becomes missing. Compare CMSTDTC before and after the
#           call to see this.
# Step 5.2  Join cm_dy to cm_dates, so that you keep the ISO 8601 dates. Both datasets
#           come from raw_cm. Which variables are the keys?
# Step 5.3  Derive CMSEQ. Sort by STUDYID, USUBJID, CMTRT and CMSTDTC.
# Step 5.4  Print USUBJID, CMSEQ, CMTRT, the dates and the study days.
#
# Expected  : the day of RFSTDTC is Day 1 and the day before is Day -1. There is no Day 0.
#             Records with a partial date have the date but no study day.
#             CMSEQ starts at 1 for each subject.

# Write your code here




# Exercise 6: Write a program to derive the epoch. ----
#
# Variables : EPOCH
# Input     : cm_days, dm, raw_cm, study_ct
# Output    : cm_epoch
# Functions : derive_study_day(), left_join(), condition_add(), hardcode_ct()
#
#   Order   Condition                                   EPOCH
#   1       CMSTDY is before Day 1                      Screening
#   2       CMSTDY is after Day 1, and CMENDY is        Treatment
#           before RFENDY
#   3       CMSTDY is after RFENDY                      Follow-up
#   4       all other records                           Screening
#
# Step 6.1  From dm, derive RFENDY, the study day of RFENDTC. The reference date is
#           RFSTDTC. Keep USUBJID and RFENDY only.
# Step 6.2  Join RFENDY to cm_days. Then add one hardcode_ct() for each row of the table,
#           in the same order. Use codelist C99079.
#           The conditions use derived variables, so apply condition_add() to your target
#           dataset, not to raw_cm.
# Step 6.3  Count the records by EPOCH.
#
# Expected  : EPOCH is not missing for any record.
#
# Question  : row 4 has no condition. Why does it not replace the values from rows 1 to 3?
#             Which tidyverse function works in the same way?

# Write your code here




# Exercise 7: Write a program to map the supplemental qualifiers and create SUPPCM. ----
#
# Variables : ATC, ATCCD, CMDICVER
# Input     : cm_epoch, raw_cm
# Output    : cm_split, a list with CM and SUPPCM
# Functions : mutate(), assign_no_ct(), generate_sdtm_supp()
#
#   QNAM        QLABEL                                QORIG   Rule
#   ATC         ATC Level 1 Term                      eDT     ATC term
#   ATCCD       ATC Level 1 Code                      eDT     ATC code
#   CMDICVER    Medical Coding Dictionary & Version   eDT     dictionary name and version,
#                                                             separated by a space
#
# Step 7.1  In raw_cm, create CMDICVER_RAW from the dictionary name and version.
# Step 7.2  Map ATC, ATCCD and CMDICVER from raw_cm. Save the result as cm_qual.
# Step 7.3  Create a dataset supp_spec from the table above with the columns Variable,
#           Label and Origin. Use exactly these column names.
# Step 7.4  Split cm_qual with generate_sdtm_supp(). Use idvar = NULL, and the function
#           takes CMSEQ. In sdtm.oak 0.2.0, idvar = "CMSEQ" gives an error.
# Step 7.5  Count the SUPPCM records by IDVAR, QNAM and QLABEL.
#
# Expected  : IDVAR is "CMSEQ". SUPPCM has three records for each CM record.

# Write your code here




# Exercise 8: Write a program to finalise CM and SUPPCM. ----
#
# Input     : cm_split, cm_labels, supp_labels
# Output    : cm, suppcm
# Functions : select(), mutate(), across(), arrange(), set_variable_labels()
#
# Step 8.1  CM:
#             - keep the 16 variables in the order of cm_labels
#             - make CMSEQ, CMDOSE, CMSTDY and CMENDY numeric (double, not integer)
#             - convert all other variables to character, and missing values to ""
#             - sort by USUBJID and CMSEQ
#             - add the variable labels
# Step 8.2  SUPPCM: convert all variables to character, and missing values to "". Sort by
#           USUBJID, IDVARVAL and QNAM. Add the labels from supp_labels.
# Step 8.3  Check the dimensions of both datasets.
#
# Expected  : cm has 16 variables and suppcm has 10 variables.

# Write your code here




# Exercise 9: Write a program to QC your CM and SUPPCM against the final datasets. ----
#
# Input     : cm, suppcm, v_cm, v_suppcm
# Functions : diffdf()
#
# Step 9.1  Compare cm with v_cm. The keys are USUBJID and CMSEQ.
# Step 9.2  Compare suppcm with v_suppcm. The keys are USUBJID, IDVARVAL and QNAM.
#
# If a difference remains, find out which dataset is wrong. Do not change your program
# only to make the comparison clean.

# Write your code here
