source("~/Documents/2025-2026/LTM/Listening-to-Mothers/Report 2/Cleaning/ApplyDictionary2.R")
source("~/Documents/2025-2026/LTM/Listening-to-Mothers/Fig_Helpful_Functions.R")
# ----
# FIG 3.1 MORBPERSIST ----
r_svysummary(include = c("MORBPERSIST_A25"), 
             data = filter(LTM_dsn, 
                           MORB_A25 %in% c("A major new problem", 
                                           "A minor new problem") & 
                             TIME_SINCE_BIRTH >= 24))

# BASES 
r_svysummary(include = "MORBPERSIST_A22")
LTM_final %>% 
  filter(MORB_A22 %in% c("A major new problem", 
                         "A minor new problem") & 
           TIME_SINCE_BIRTH >= 24) %>% 
  nrow()

# FIG 3.2 WT GAIN-LOSS ----
# WEIGHTGAIN_R is pre-preg to pregnancy 
# WEIGHTLOSS_Q1 is pregnancy to time of Q1
# WEIGHTLOSS_Q2 is Q1 to Q2
r_svysummary(include = c("PREPREG_WEIGHTR","PREG_WEIGHTR","CURRWEIGHT_Q2R"),
             data = filter(LTM_dsn, Q2FIELD %in% c("Original Fielding", "Refield") & 
                             !is.na(WEIGHTLOSS_Q2)))

r_svysummary(by = "TIME_SINCE_BIRTH_HALF_2", 
             include = c("WEIGHTLOSS_Q2"), 
             data = filter(LTM_dsn, Q2FIELD %in% c("Original Fielding", "Refield") & 
                             !is.na(WEIGHTLOSS_Q2)))

# FIG 3.3 BC CONTROL ----
r_svysummary(include = c("BCTONROL"))

# FIG 3.4 BC OFFERED ----
r_svysummary(include = c("BCOFFEREDC1", "BCOFFEREDC2", "BCOFFEREDC3", 
                         "BCOFFEREDC4", "BCOFFEREDC5"), 
             data = filter(LTM_dsn, BCACQUIRE == "Yes, I needed a health care provider to get the birth control I wanted"))

# FIG 3.5 BC PROVIDED ----
r_svysummary(include = "BCONTROL")
# FIG 3.6 CONTRACOER ----
# RACE INSURANCE URBANICITY PARITY DISABILITY
r_svysummary(by = "RACE",
             include = "CONTRACOER")

# FIG 3.7 MATHOSP ----
r_svysummary(by = "RACE",
             include = c("MATHOSP_ANY", "MATHOSPC2", "MATHOSPC3"))

r_svysummary(include = c("PTLEAVE"))

# FIG 3.8 MATER ----
# RACE INSURANCE AGE4 DISABILITY MODE1INDEX URBANICITY2
r_svysummary(by = "URBANICITY2",
             include = "MATER_ANY")
# FIG 3.9 BABYHOSP ----
# RACE INSURANCE AGE4 DISABILITY
r_svysummary(by = "RACE",
             include = "BABYHOSP2", 
             data = filter(LTM_dsn, 
                           BABYHOSP2 != "I’d prefer not to answer"))

# FIG 3.10 BABYER ----
# RACE INSURANCE AGE4 DISABILITY
r_svysummary(by = "RACE",
             include = "BABYER", 
             data = filter(LTM_dsn, 
                           BABYER != "I’d prefer not to answer"))

# FIG 3.11 CURREL ----
# MARRIED RACE INSURANCE
r_svysummary(by = "RACE", 
             include = "CURRREL_R")

# FIG 3.12 SELF CARE ----
r_svysummary(by = "PARITY", 
             include = c('SELFCARE_A1', 'SELFCARE_A2', 'SELFCARE_A3',
                         'SELFCARE_A4', 'SELFCARE_A5', 'SELFCARE_A6'))


# FIG 3.13 SUPPORT1 ----
# SUPPORT
r_svysummary(include = c("FAMFRISUPP_A1", 'FAMFRISUPP_A2',
                         'FAMFRISUPP_A3', 'FAMFRISUPP_A4'))

# FIG 3.14 SUPPORT2 ----
r_svysummary(include = c("MAXSUPP_A1", 'MAXSUPP_A2',
                         'MAXSUPP_A3', 'MAXSUPP_A4'))
# FIG 3.15 CAREGIVE ----
# RACE INSURANCE PARITY
r_svysummary(by = "PARITY", 
             include = "CAREGIVE")

# FIG 3.16 CAREGIVE1 ----
r_svysummary(include = c("CAREGIVE1C1", 'CAREGIVE1C2', 'CAREGIVE1C3',
                         'CAREGIVE1C4', 'CAREGIVE1C5', 'CAREGIVE1C6', 
                         'CAREGIVE1C7', 'CAREGIVE1C8'),
             data = filter(LTM_dsn, CAREGIVE == "Yes"))
# FIG 3.17 STUDENT ----
# RACE INSURANCE DISABILITY 
r_svysummary(by = "DISABILITY",
             include = "STUDENT_R")

# RACE INSURANCE DISABILITY 
r_svysummary(#by = "RACE",
  include = "PARTSTUDENT_R")

r_svysummary(include = "TIME_SINCE_BIRTH",
             data = filter(LTM_dsn, 
                           Q2FIELD %in% c("Original Fielding", "Refield")))

# FIG 3.18 MH2WK_ANX ----
# RACE INSURANCE DISABILITY ENGPROFSIMP
r_svysummary(by = "RACE", 
             include = "MH2WK_ANX")
# FIG 3.19 MH2WK_DEP ----
# RACE INSURANCE DISABILITY ENGPROFSIMP
r_svysummary(by = "RACE", 
             include = "MH2WK_DEP")
# FIG 3.20 PSYCH ----
# RACE, INSURANCE, DISABILITY2
r_svysummary(by = "DISABILITY2", 
             include = "PHQ4_MH2WK_PSYCH")

# FIG 3.21 ANX DEP PREV ----
# RACE, MODE1INDEX, INSURANCE, DISABILITY
r_svysummary(by = "MODE1INDEX",
             include = c("PP_UNMET_NEEDS"), 
             data = filter(LTM_dsn, MH2WK_ANXDEP == 1))
r_svysummary(include = c("TIME_SINCE_BIRTH"), 
             data = filter(LTM_dsn, MH2WK_ANXDEP == 1))

# FIG 3.22 PPTREATMENT ----
# RACE INSURANCE URBANICITY2 MODE1INDEX AGE4
r_svysummary(by = "RACE",
             include = 'PP_SUPP_ONLY',
             data = filter(LTM_dsn, MH2WK_ANXDEP == 1))
# FIG 3.23 PPMHSUPP ----
# RACE, INSURANCE, URBANICITY2, DISABILITY, PARITY, MODE1INDEX, AGE4
r_svysummary(by = "URBANICITY2",
             include = c("PP_SUPP_ONLY"),
             data = filter(LTM_dsn, 
                           MH2WK_ANXDEP == 1))

r_svysummary(by = "AGE4",
             include = c("PP_ANYSUPP"),
             data = filter(LTM_dsn, 
                           MH2WK_ANXDEP == 1))
r_svysummary(by = "PP_ANYSUPP",
             include = c("PHQ4_MH2WK_DEP"))
r_svysummary(by = "PP_ANYSUPP",
             include = c("PHQ4_MH2WK_ANX"))

# FIG 3.24 COUNSEL BARR ----
r_svysummary(include = c("COUNSELBARRC1", 'COUNSELBARRC2', 'COUNSELBARRC3', 
                         'COUNSELBARRC4', 'COUNSELBARRC5', 'COUNSELBARRC6', 
                         'COUNSELBARRC7', 'COUNSELBARRC8'),
             data = filter(LTM_dsn, 
                           COUNSELINT == "Yes"))

# FIG 3.25 TRAUMA ----
# RACE INSURANCE MODE1INDEX BIRTHATTEND_R DISABILITY2
r_svysummary(by = "BIRTHATTEND_R",
             include = "MATTRAUMA", 
             data = filter(LTM_dsn, MODE1INDEX == "Vaginal all"))

# FIG 3.26 TRAUMA EFFECT ----
r_svysummary(include = c("TRAUMADETC1", "TRAUMADETC2", "TRAUMADETC3",
                         "TRAUMADETC4", "TRAUMADETC5"),
             data = filter(LTM_dsn,MATTRAUMA == "Yes" ))

# FIG 3.27 PTSD ----
# RACE, INSURANCE, MODE1INDEX DISABILITY2
r_svysummary(by = "BIRTHATTEND_R", 
             include = "PROBABLEPTSD_R", 
             data = filter(LTM_dsn, MODE1INDEX == "Vaginal all"))

# FIG 3.28 BOND ----
# RACE INSURANCE DISABILITY2
r_svysummary(by = "DISABILITY",
             include = "BOND_R")

# FIG 3.29 BOND2 ----
# MH2WK_ANX MH2WK_DEP PHQ4_MH2WK_PSYCH PROBABLEPTSD_R
r_svysummary(by = "MH2WK_ANX",
             include = "MATTRAUMA")

# FIG 3.30 BABYHEALTH ----
r_svysummary(include = "BABYHEALTH")

# FIG 3.31 INFEED TREND ----
# FIG. 3.31a 
count_svysummary(include = "FEED1WEEK_ONLY",
                 data = filter(LTM_dsn, TIME_SINCE_BIRTH_MONTH >= 6))

count_svysummary(#by = "BFEXCSAT", 
  include = "BFEXC_R2c", 
  data = filter(LTM_dsn, TIME_SINCE_BIRTH_MONTH >= 6))

# FIG. 3.31b 
count_svysummary(include = "FEED1WEEKC1",
                 data = filter(LTM_dsn, TIME_SINCE_BIRTH_MONTH >= 12))

raw_svysummary(include = "BFANY_R", 
               data = filter(LTM_dsn, TIME_SINCE_BIRTH_MONTH >= 12))

# SASTISFACTION
r_svysummary(include = "BFEXCSAT", 
             data = filter(LTM_dsn, 
                           TIME_SINCE_BIRTH_MONTH >= 6 &
                             FEED1WEEK_ONLY == "Breastmilk" & 
                             (CURRFEEDC2 == "Formula" | 
                                CURRFEEDC3 == "Other liquids (e.g., cow’s milk, juice)" | 
                                CURRFEEDC4 == "Solid food")))

r_svysummary(include = "BFANYSAT", 
             data = filter(LTM_dsn, 
                           TIME_SINCE_BIRTH_MONTH >= 12 & 
                           FEED1WEEKC1 == "Breast milk" & 
                             Q2FIELD == "Standalone" & 
                             (CURRFEEDC2 == "Formula" | 
                                CURRFEEDC3 == "Other liquids (e.g., cow’s milk, juice)" | 
                                CURRFEEDC4 == "Solid food")))


# FIG 3.32 INFEED STOP ----
# RACE INSURANCE PARITY 
r_svysummary(by = "RACE", 
             include = "BFEXCSAT", 
             data = filter(LTM_dsn, 
                           FEED1WEEK_ONLY == "Breastmilk"))



# FIG 3.33 INFVAC1 ----
r_svysummary(include = "INFVAC")

# FIG 3.34 INFVAC ----
# RACE INSURANCE EDUC AGE4 POLIT2
r_svysummary(by = "POLIT2", 
             include = "INFVAC")

# FIG 3.35 BABYCARE ----
r_svysummary(include = c("xBABYCARETIME_B0", 'xBABYCARETIME_B1', 'xBABYCARETIME_B2',
                         'xBABYCARETIME_B3', 'xBABYCARETIME_B4', 'xBABYCARETIME_B5', 
                         'xBABYCARETIME_B6', 'xBABYCARETIME_B7', 'xBABYCARETIME_B8',
                         'xBABYCARETIME_B9'),
             data = filter(LTM_dsn, 
                           Q2FIELD %in% c("Original Fielding")))

r_svysummary(include = c("BABYCARETIME_B0", 'BABYCARETIME_B1', 'BABYCARETIME_B2',
                         'BABYCARETIME_B3', 'BABYCARETIME_B4', 'BABYCARETIME_B5', 
                         'BABYCARETIME_B6', 'BABYCARETIME_B7', 'BABYCARETIME_B8'),
             data = filter(LTM_dsn, 
                           Q2FIELD %in% c("Original Fielding")))

