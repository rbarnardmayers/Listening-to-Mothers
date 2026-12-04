source("~/Documents/2025-2026/LTM/Listening-to-Mothers/Report 2/Cleaning/ApplyDictionary2.R")
source("~/Documents/2025-2026/LTM/Listening-to-Mothers/Fig_Helpful_Functions.R")

# FIG 5.1 HCQUAL QUALCARE COMP ----
r_svysummary(include = c("HCQUAL_R", "QUALCARE_R"), 
             data = filter(LTM_dsn, Q2FIELD %in% c("Original Fielding", "Refield")))

# FIG 5.2 HCQUAL ----
# RACE INSURANCE PARITY DISABILITY
# URBANICITY2 BIRTHATTEND2 MODE1INDEX
r_svysummary(#by = "RACE",
  include = "HCQUAL_R")

# FIG 5.3 QUALCARE ----
# RACE INSURANCE PARITY DISABILITY
# URBANICITY2 BIRTHATTEND2 MODE1INDEX
r_svysummary(#by = "MODE1INDEX",
  include = "QUALCARE_R")


# FIG 5.4 CARECONC ----
r_svysummary(#by = "RACE", 
  include = c("CARECONC_R"))

r_svysummary(by = "RACE",
             include = "CARECONC1_R", 
             data = filter(LTM_dsn, CARECONC_R == "Important"))

# FIG 5.5 CARECONC4 ----
# RACE PROVIDER2_R  
r_svysummary(#by = "MARRIED", 
  include = c("CARECONC4_R"))

r_svysummary(by = "PROVIDER2_R",
             include = "CARECONC5_R", 
             data = filter(LTM_dsn, CARECONC4_R == "Important"))

# FIG 5.6 CARECONC2 ----
# xResLanguage ENGPROFSIMP
r_svysummary(by = "ENGPROFSIMP", 
             include = c("CARECONC2_R"), 
             data = filter(LTM_dsn, LANGHOMEC1 == "Not selected"))

r_svysummary(by = "ENGPROFSIMP",
             include = "CARECONC3_R", 
             data = filter(LTM_dsn, LANGHOMEC1 == "Not selected" & 
                             CARECONC2_R == "Important"))
# FIG 5.7 INTERPRET ----
# ENGPROFSIMP LANGSIMP
r_svysummary(by = "ENGPROFSIMP", 
             include = c("INTERPRET_R"), 
             data = filter(LTM_dsn, LANGHOMEC1 == "Not selected"))

r_svysummary(by = "ENGPROFSIMP", 
             include = c("INTERPRET1_R"), 
             data = filter(LTM_dsn, LANGHOMEC1 == "Not selected" & 
                             INTERPRET_R == "Often Needed"))


r_svysummary(by = "INTERPRET_R",
             include = "INTERPRET1_R", 
             data = filter(LTM_dsn, LANGHOMEC1 == "Not selected"))

# FIG 5.8 ERRORCONCERN ----
r_svysummary(include = c('ERRORCONCERN_A1_R', 'ERRORCONCERN_A2_R',
                         'ERRORCONCERN_A3_R', 'ERRORCONCERN_A4_R',
                         'ERRORCONCERN_A5_R'))

r_svysummary(include = c('ERRORCONCERN_A4_R'))

r_svysummary(include = c('ERRORCONCERN_A3_R'),
             data = filter(LTM_dsn, NICU %in% c("Yes, for part of the time in the hospital", 
                                                "Yes, for the entire time in the hospital")))
# RACE RESPONSIBTIER
r_svysummary(by = "RESPONSIBTIER",
             include = c('ERRORCONCERN_A1_R', 'ERRORCONCERN_A2_R',
                         'ERRORCONCERN_A3_R', 'ERRORCONCERN_A4_R',
                         'ERRORCONCERN_A5_R'))
# RACE 
r_svysummary(by = "RACE",
             include = c('ERRORCONCERN_A1', 'ERRORCONCERN_A2',
                         'ERRORCONCERN_A3', 'ERRORCONCERN_A4',
                         'ERRORCONCERN_A5'))

# FIG 5.9 CTJUDGE ----
r_svysummary(include = c("CTJUDGEC1", "CTJUDGEC2", "CTJUDGEC3", "CTJUDGEC4",
                         'CTJUDGEC5', 'CTJUDGEC6', 'CTJUDGEC7','CTJUDGEC8',
                         'CTJUDGEC9', 'CTJUDGEC10', 'CTJUDGEC11', 'CTJUDGEC12',
                         'CTJUDGEC13','CTJUDGEC14', 'CTJUDGEC15', 
                         'CTJUDGEC16', 'CTJUDGEC17','CTJUDGEC18', 
                         'CTJUDGEC19', 'CTJUDGEC20'))
# FIG 5.10 CTJUDGE specifics ----
# Immigration status - CTJUDGEC10 BIRTHCOUNTRYUS == "Any other country"
# Disability - CTJUDGEC12 DISABILITY2 == "Yes"
# Accent - CTJUDGEC8  LANGHOMEC1 == "Not selected" | BIRTHCOUNTRYUS == "Any other country"
# Sexual orientation - CTJUDGEC5 SEXORIENT != "Straight"
# Mental health - CTJUDGEC11 MH2WK_ANXDEP == 1
# Insurance - CTJUDGEC14 INSURANCE == "Medicaid" | INSURC6 == "I had no health insurance for my recent birth"
# Race - CTJUDGEC9 RACE != "White"
# BMI - CTJUDGEC7 BMI4_PREPREG %in% c("Underweight", "Obese+") - CTJUDGEC7
# Marital status - CTJUDGEC4 MARRIED != "Married"
r_svysummary(include = c("CTJUDGEC4"),
             data = filter(LTM_dsn, MARRIED == "Separated/Single"))

r_svysummary(include = c("CTJUDGEC1", "CTJUDGEC2", "CTJUDGEC3", "CTJUDGEC4",
                         'CTJUDGEC5', 'CTJUDGEC6', 
                         'CTJUDGEC11', 
                         'CTJUDGEC13', 'CTJUDGEC15', 
                         'CTJUDGEC16', 'CTJUDGEC17','CTJUDGEC18', 
                         'CTJUDGEC19', 'CTJUDGEC20'),
             data = filter(LTM_dsn, CTJUDGE_ANY == "Some"))

r_svysummary(include = c("CTJUDGEC10"),
             data = filter(LTM_dsn, CTJUDGE_ANY == "Some" & 
                             BIRTHCOUNTRYUS == "Any other country"))

r_svysummary(by = "CTJUDGE_AGE",
             include = "AGE_EXT")

# CTJUDGE_AGE
LTM_final %>% 
  subset(CTJUDGEC19O != "") %>% 
  select(c(CTJUDGEC19O, CTJUDGE_AGE)) %>% 
  View()
# FIG 5.11 JUDEGEFFECT ----
r_svysummary(include = c("JUDGEEFFECTC1", 'JUDGEEFFECTC2', 'JUDGEEFFECTC3', 
                         'JUDGEEFFECTC4', 'JUDGEEFFECTC5', 'JUDGEEFFECTC6', 
                         'JUDGEEFFECTC7', 'JUDGEEFFECTC8', 'JUDGEEFFECTC9',
                         'JUDGEEFFECTC10', 'JUDGEEFFECTC11', 'JUDGEEFFECTC12'),
             data = filter(LTM_dsn, CTJUDGE_ANY == "Some"))

# FIG 5.12 FITPARENT ----
# RACE INSURANCE PARITY DISABILITY MARRIED
r_svysummary(#by = "RACE",
             include = "FITPARENT")

# FIG 5.13 DRUGTEST ----
r_svysummary(include = c('DRUGTESTC1', 'DRUGTESTC2', 'DRUGTESTC3',
                         'DRUGTESTC4', 'DRUGTESTC5', 'DRUGTESTC6', 
                         'DRUGTESTC7', 'DRUGTESTC8', 'DRUGTESTC9'))

# FIG 5.14 CPS Flowchart PPT ----
count_svysummary(include = "REPORT2", data = filter(LTM_dsn, REPORT == "Yes, I was concerned"))
count_svysummary(include = "REPORT3", data = filter(LTM_dsn,  
                                                    REPORT == "Yes, I was concerned" & 
                                                      REPORT2 == "Yes, someone reported me to authorities"))
count_svysummary(include = "REPORT4", 
             data = filter(LTM_dsn, 
                           REPORT == "Yes, I was concerned" & 
                           REPORT2 == "Yes, someone reported me to authorities" & 
                             REPORT3 == "Yes, there was an investigation"))


r_svysummary(include = "REPORT", 
             data = filter(LTM_dsn, 
                           REPORT != "I’d prefer not to answer")) 

r_svysummary(include = "REPORT2", 
             data = filter(LTM_dsn, 
                           REPORT == "Yes, I was concerned" & 
                             REPORT2 != "I’d prefer not to answer"))

r_svysummary(include = "REPORT3", 
             data = filter(LTM_dsn, REPORT == "Yes, I was concerned" &
                           REPORT2 == "Yes, someone reported me to authorities" & 
                             REPORT3 != "I’d prefer not to answer"))

r_svysummary(include = "REPORT4", 
             data = filter(LTM_dsn, 
                           REPORT == "Yes, I was concerned" &
                           REPORT2 == "Yes, someone reported me to authorities" & 
                             REPORT3 == "Yes, there was an investigation"))


# FIG 5.15 TIMETOCARE ----
r_svysummary(include = c("xPPCTIME", 
                         "xPNCTIME"))

r_svysummary(by = "URBANICITY2", 
             include = c("CARETIME_AVG", 
                         "CAREDIST_AVG"))

# FIG 5.16 PPDISTANCE ----
r_svysummary(include = c("xPREDISTANCE_R", 
                         "xPOSTDISTANCE_R"))

# FIG 5.17 PNCDISTANCESUBS ----
# RACE INSURANCE URBANICITY2
r_svysummary(by = "RACE", 
             include = c("CAREDIST_AVG_10", 
                         "CAREDIST_AVG_20"))
# FIG 5.18 HOSPDISTANCE ----
r_svysummary(by = "URBANICITY2",
             include = c("HOSPDISTANCE", "HOSPTIME_R"))

r_svysummary(by = "URBANICITY2",
             include = c("xHOSPDISTANCE", "xHOSPTIME"))

# FIG 5.19 HOSPTIME ----
r_svysummary(include = "xHOSPTIME")

# FIG 5.20 INSURGAP ----
# RACE INSURANCE DISABILITY MARRIED AGE4
r_svysummary(by = "RACE", 
             include = "xHOPSTIME")

# FIG 5.21 FUTUREBABYDIFF ----
r_svysummary(include = c('FUTUREBABYDIFF1_A1R', 'FUTUREBABYDIFF1_A2R', 
                         'FUTUREBABYDIFF1_A3R', 'FUTUREBABYDIFF1_A4R'), 
             data = filter(LTM_dsn, FUTUREBIRTH != '0'& 
                             FUTUREBIRTH != "I'd prefer not to answer"))


# FIG 5.22 MWFUTUREINT ----
# RACE, INSURANCE, PROVIDER2_R, BIRTHATTEND_R
r_svysummary(by = "RACE", 
             include = "FUTUREBABYDIFF1_A1R", 
             data = filter(LTM_dsn, FUTUREBIRTH != '0' & 
                             FUTUREBIRTH != "I'd prefer not to answer"))

r_svysummary(by = "RACE", 
             include = "FUTUREBABYDIFF1_A1R2", 
             data = filter(LTM_dsn, FUTUREBIRTH != '0' & 
                             FUTUREBIRTH != "I'd prefer not to answer"))


# FIG 5.23 MIDWIFECONCERN ----
r_svysummary(include = c("MIDWIFECONCERNC1", 'MIDWIFECONCERNC2', 
                         'MIDWIFECONCERNC3', 'MIDWIFECONCERNC4', 
                         'MIDWIFECONCERNC5', 'MIDWIFECONCERNC6', 
                         'MIDWIFECONCERNC7'))
# FIG 5.24 DOULAFUTUREINT ----
# RACE, INSURANCE, RESPONSIBTIER, DOULAANY
r_svysummary(by = "RACE", 
             include = "FUTUREBABYDIFF1_A4R", 
             data = filter(LTM_dsn, FUTUREBIRTH != '0' & 
                             FUTUREBIRTH != "I'd prefer not to answer"))

r_svysummary(by = "RACE", 
             include = "FUTUREBABYDIFF1_A4R2", 
             data = filter(LTM_dsn, FUTUREBIRTH != '0' & 
                             FUTUREBIRTH != "I'd prefer not to answer"))

# FIG 5.25 DOULAWANT ----
r_svysummary(include = c('DOULAWANT_ANY', "DOULAWANT_ALLTHREE",
                         "DOULAWANT_BIRTHONLY"),
             data = filter(LTM_dsn, FUTUREBABYDIFF1_A4 == "I definitely would want this"))

count_svysummary(include = "DOULAWANT_ANY")

# FIG 5.26 DOULACONCERN ----
r_svysummary(include = c(DOULACONCERNC1, DOULACONCERNC2, DOULACONCERNC3,
                         DOULACONCERNC4, DOULACONCERNC5, DOULACONCERNC6), 
             data = filter(LTM_dsn, xFUTUREBIRTH %in% c("1 more", "2 more", "3+ or more") & 
                             FUTUREBABYDIFF1_A4 == "I definitely would not want this"))
# FIG 5.27 BIRTHCTRFUTUREINT ----
# RACE, INSURANCE, BIRTHCOUNTRYUS
r_svysummary(by = "RACE", 
             include = "FUTUREBABYDIFF1_A2R", 
             data = filter(LTM_dsn, FUTUREBIRTH != '0' & 
                             FUTUREBIRTH != "I'd prefer not to answer"))

r_svysummary(by = "RACE", 
             include = "FUTUREBABYDIFF1_A2R2", 
             data = filter(LTM_dsn, FUTUREBIRTH != '0' & 
                             FUTUREBIRTH != "I'd prefer not to answer"))
# FIG 5.28 HOMEBIRTHFUTUREINT ----
# RACE, INSURANCE, URBANICITY2
r_svysummary(by = "RACE", 
             include = "FUTUREBABYDIFF1_A3R", 
             data = filter(LTM_dsn, FUTUREBIRTH != '0' & 
                             FUTUREBIRTH != "I'd prefer not to answer"))

r_svysummary(by = "RACE", 
             include = "FUTUREBABYDIFF1_A3R2", 
             data = filter(LTM_dsn, FUTUREBIRTH != '0' & 
                             FUTUREBIRTH != "I'd prefer not to answer"))


# FIG 5.29 WICBEN ----
r_svysummary(by = "MODE1INDEX", 
             include = c('WICOFFER_R'), 
             data = filter(LTM_dsn, Q2FIELD %in% c("Original Fielding") & 
                             WICANY == 1))

# CURRREL_R
r_svysummary(by = "DISABILITY", 
             include = "WICBEN")
# FIG 5.30 WICPP ----
# RACE INSURANCE PARITY CURRREL_R DISABILITY
r_svysummary(by = "RACE",
             include = "WICPP_ONLY")

r_svysummary(by = "PARITY",
             include = c("WICPPC1", "WICPPC2",
                         "WICPP_ANY", 'WICPP_ONLY'))



# FIG 5.31 WICVALUE ----
# WICVALUE 949
r_svysummary(include = "WICVALUE_A7", 
             data = filter(LTM_dsn, 
                           !(WICVALUE_A7 %in% c("I did not use this service", 
                                                "I’d prefer not to answer"))))

# FIG 5.32 WICFEEDING ----
r_svysummary(include = c('WICFEEDING_A1', 'WICFEEDING_A2', 
                         'WICFEEDING_A3', 'WICFEEDING_A4'), 
             data = filter(LTM_dsn, Q2FIELD %in% c("Original Fielding") & 
                             WICANY == 1))

# FIG 5.33 SNAP ----
# RACE INSURANCE PARITY DISABILITY
r_svysummary(by = "RACE", 
             include = c("SNAP_ANY"))

# DELETE FIG 5.35 RESOURCEVALUE ----

# FIG 5.34 RESOURCEVALUE ----
# RESOURCEVALUE
LTM_final %>% 
  filter(RESOURCEVALUE2_A10 %in% c("Not valuable", 
                                   "Somewhat valuable", 
                                   "Very valuable")) %>% 
  nrow()

r_svysummary(include = c(paste0("RESOURCEVALUE2_A", 1:10)))

r_svysummary(include = "RESOURCEVALUE2_A10", 
             data = filter(LTM_dsn, 
                           RESOURCEVALUE2_A10 %in% c("Not valuable", 
                                                     "Somewhat valuable", 
                                                     "Very valuable")))


# FIG 5.36 RESOURCETRUST ----
# 5.RESOURCETRUST
r_svysummary(include = paste0("RESOURCETRUST_A", 1:21),#, "_N"),
             data = filter(LTM_dsn, 
                           Q2FIELD == "Original Fielding"))


# FIG 5.37 COVID ----
# COVID
# RACE, INSURANCE, URBANICITY2 DISABILITY
r_svysummary(by = "RACE", 
             include = "ANYCOVID")


# FIG 5.38 COVIDVAC ----
# RACE, INSURANCE, DISABILITY, POLIT2
r_svysummary(#by = "RACE", 
  include = "COVIDVACC2")
 
# RACE, INSURANCE, DISABILITY, POLIT2
r_svysummary(by = "RACE", 
             include = c("COVIDVACC_ANY"))


# FIG 5.39 BABYCOVID ----
# RACE INSURANCE
r_svysummary(by = "RACE", 
             include = "BABYCOVID")
# FIG 5.40 CLIMATE ----
r_svysummary(include = c('CLIMATEC1', 'CLIMATEC2', 'CLIMATEC3', 
                         'CLIMATEC4', 'CLIMATEC5', 'CLIMATEC6',
                         'CLIMATEC7', 'CLIMATEC8', 'CLIMATEC9'))
# FIG 5.41 CLIMATEIMPACT ----
# CLIMATE
# CENSUS_REG
r_svysummary(#by = "CENSUS_REG", 
  include = paste0("CLIMATEC", 1:9))

r_svysummary(include = paste0("CLIMATEIMPACTC", 1:18),
             data = filter(LTM_dsn, ANY_CLIMATE > 0))

# FIG 5.42 NEWSIMPACT ----
r_svysummary(include = "NEWSIMPACT", 
             data = filter(LTM_dsn, NEWSIMPACT != "I’d prefer not to answer"))







