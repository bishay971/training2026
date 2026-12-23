# R Trainer: Bishwas Adhikari (linkedin.com/in/bishay971)
# copyright: © 2026. Unauthorized distribution or reuse prohibited.

# SDTM VS: EXERCISES (Study TRA-025)
#
# Goal: build the SDTM VS domain from four raw sources. Each source is collected
# in a different way, so each one needs a different approach. Work in order,
# because later exercises use the datasets created in earlier ones.
#
# Raw data
#   raw_vs     Vital signs at Screening and Week 6
#   raw_vs1    Vital signs before and after infusion, Day 1 to Day 5
#   raw_vs2    Height and weight at Screening
#   raw_vs3    Unscheduled readings sent by a device vendor
#   dm         SDTM DM domain
# Reference tables
#   ct_vs      VSTESTCD, VSTEST and standard unit
#   visit_map  VISITNUM, VISIT and VISITDY for scheduled visits
#   vs_spec    Variables of the final VS, in order, with label, type and length
#


library(tidyverse)  
library(labelled)

rsetup::get_data("vs")

# Look at the data and the column labels before you start
glimpse(raw_vs)
look_for(raw_vs)


# Exercise 1: Screening and Week 6 (raw_vs) ------------------------------------
# Create vs1 with one row per subject, visit and test (SYSBP, DIABP, PULSE,
# RESP, TEMP).
#
# Keep: USUBJID, VSSPID, VSTESTCD, VSPOS, VSORRES, VSORRESU, VSSTAT, VSREASND,
#       VISITNUM, VSDTC




# Exercise 2: Pre and post infusion (raw_vs1) ----------------------------------
# Create vs2 with one row per subject, day, timepoint and test. Here the
# timepoint is hidden in the column names (VS1HR_PRE, VS1HR_POST).
#
# Keep: USUBJID, VSSPID, VSTESTCD, VSORRES, VSORRESU, VSSTAT, VSREASND,
#       VISITNUM, VSDTC, VSTPT, VSTPTNUM




# Exercise 3: Height and Weight (raw_vs2) --------------------------------------
# Create vs3. The site typed the value, unit and even the reason not done into
# one text field, VS2RESULT.
#
# Keep: USUBJID, VSSPID, VSTESTCD, VSORRES, VSORRESU, VSSTAT, VSREASND,
#       VISITNUM, VSDTC





# Exercise 4: Unscheduled vendor readings (raw_vs3) ----------------------------
# Create vs4. This data did not come from the eCRF, so clean it before mapping.
#
# Keep: USUBJID, VSSPID, VSTESTCD, VSORRES, VSORRESU, VISITNUM, VSDTC




# Exercise 5: Append, standardize and derive BMI -------------------------------
# Create vs_all from vs1, vs2, vs3 and vs4.




# Exercise 6: Study day, epoch and baseline ------------------------------------
# Create vs_flag from vs_all and dm.




# Exercise 7: Finalize the VS domain -------------------------------------------
# Create vs, the final SDTM dataset.


