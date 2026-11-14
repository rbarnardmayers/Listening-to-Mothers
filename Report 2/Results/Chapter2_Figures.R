source("~/Desktop/LTM/Listening-to-Mothers/Report 2/Cleaning/ApplyDictionary2.R")
source("~/Documents/2025-2026/LTM/Listening-to-Mothers/Fig_Helpful_Functions.R")

# FIG 2.1 BIRTHVIEW----
# FIG 2.2 BIRTHVIEW SUBS ----
# FIG 2.3 PRESSURE ----
r_svysummary(include = c("PRESSURE_A1", 'PRESSURE_A2', 'PRESSURE_A3', 'PRESSURE_A4', 
                         'PRESSURE_A5', 'PRESSURE_A6'),
             data = filter(LTM_dsn, UNPLANNED_SCREEN == "Unplanned"))

# FIG 2.4 PRESSURE CSEC SUBS ----
# RACE, INSURANCE, PRIOR_C, PARITY, DISABILITY2
r_svysummary(by = "RACE", 
             include = "PRESSURE_A5")

# FIG 2.5 PRESSURE CSEC MODE ----
r_svysummary(by = "MODE2INDEX", 
             include = "PRESSURE_A5")

r_svysummary(by = "MODE2INDEX", 
             include = "PRESSURE_A5", 
             data = filter(LTM_dsn, PARITY == "Nulliparous"))

# FIG 2.6 PRESSURE INDUCTION----
r_svysummary(by = "UNPLANNED_VAG", 
             include = "PRESSURE_A1",
             data = filter(LTM_dsn, UNPLANNED_SCREEN == "Unplanned"))

r_svysummary(by = "PRESSURE_A1", 
             include = "UNPLANNED_VAG",
             data = filter(LTM_dsn, UNPLANNED_SCREEN == "Unplanned"))

r_svysummary(by = "MEDINDUCE", 
             include = "PRESSURE_A1",
             data = filter(LTM_dsn, PARITY == "Nulliparous"))
# PLANNEDFEEDC1 PLANNEDFEED PLANNEDFEED_ONLY
r_svysummary(by = "PLANNEDFEEDC1", 
             include = "PRESSURE_A6")

# FIG 2.7 CSECT FEEL----
r_svysummary(#by = "PRESSURE_A5", 
  include = c("CSECTFEEL_POS", "CSECTFEEL_NEG", 'CSECTFEEL_ALL'), 
  data = filter(LTM_dsn, MODE1INDEX == "Cesarean all"))

LTM_final %>% 
  subset(CSECTFEELC10O != "") %>%
  select(c(CSECTFEEL_ALL, CSECTFEEL_POS, CSECTFEEL_NEG, CSECTFEELC10, CSECTFEELC10O)) %>% 
  View()

# FIG 2.8 CS FEEL X MODE----
# MODE2INDEX 
r_svysummary(by = "MODE2INDEX", 
             include = c("CSECTFEEL_POS", "CSECTFEEL_NEG", 'CSECTFEEL_ALL'), 
             data = filter(LTM_dsn, MODE1INDEX == "Cesarean all" & 
                             PARITY == "Multiparous"))

# BIRTHVIEW_R CSECTIONTYPE PRESSURE_A5 MODE2INDEX
r_svysummary(#by = "MODE2INDEX", 
  include = c("CSECTFEEL_POS", "CSECTFEEL_NEG"),
  data = filter(LTM_dsn, MODE1INDEX == "Cesarean all"))

r_svysummary(by = "BIRTHVIEW_R", 
             include = c("CSECTFEEL_ALL"),
             data = filter(LTM_dsn, MODE1INDEX == "Cesarean all"))


# FIG 2.9 TRUSTTEAM ----
# RACE INSURANCE BIRTHATTEND_2 ENGPROF DISABILITY
r_svysummary(by = "DISABILITY", 
             include = "TRUSTTEAM_NONE")
# FIG 2.10 MISTRUST ----
r_svysummary(include = c("MISTRUSTC1", 'MISTRUSTC2', 'MISTRUSTC3', 'MISTRUSTC4', 
                         'MISTRUSTC5', 'MISTRUSTC6', 'MISTRUSTC7', 'MISTRUSTC8'))
# FIG 2.11 SAFETY ----
# RACE INSURANCE MODE1INDEX DISABILITY RESPONSIBTIER
r_svysummary(by = "DISABILITY", 
             include = "NOSAFETY")
# FIG 2.12 HOSPSAFE ----
r_svysummary(include = c('HOSPSAFEC1', 'HOSPSAFEC2', 'HOSPSAFEC3', 'HOSPSAFEC4', 
                         'HOSPSAFEC5', 'HOSPSAFEC6', 'HOSPSAFEC7', 'HOSPSAFEC8', 
                         'HOSPSAFEC9', 'HOSPSAFEC10', 'HOSPSAFEC11', 'HOSPSAFEC12',
                         'HOSPSAFEC13', 'HOSPSAFEC14', 'HOSPSAFEC15', 'HOSPSAFEC16'),
             data = filter(LTM_dsn, SAFETY %in% c("Always safe", "Usually safe",
                                                  "Sometimes safe", "Rarely safe")))

# FIG 2.13 LACKSAFE ----
r_svysummary(include = c('LACKSAFEC1', 'LACKSAFEC2', 'LACKSAFEC3', 'LACKSAFEC4', 
                         'LACKSAFEC5', 'LACKSAFEC6', 'LACKSAFEC7', 'LACKSAFEC8', 
                         'LACKSAFEC9', 'LACKSAFEC10', 'LACKSAFEC11', 'LACKSAFEC12',
                         'LACKSAFEC13', 'LACKSAFEC14', 'LACKSAFEC15', 'LACKSAFEC16'),
             data = filter(LTM_dsn, SAFETY %in% c("Usually safe", "Sometimes safe", 
                                                  "Rarely safe", "Never safe")))


# FIG 2.14 SAFEBABY ----
# RACE DISABILITY 
r_svysummary(by = "RACE", 
             include = "NOSAFEBABY")
# FIG 2.15 MISTREAT ----
count_svysummary(include = c('MISTREATC1', 'MISTREATC2', 'MISTREATC3', 
                             'MISTREATC4', 'MISTREATC5', 'MISTREATC6', 
                             'MISTREATC7', "MISTREATC8"))

count_svysummary(include = c('THREATC3', "SHOUTC3", 'SHAREPRIVC3',
                             'FORCEDC3', 'WHOPRIVC3', 'WITHHELDC3',
                             'IGNOREC3', 'PABUSEC3'))
# FIG 2.16 ANYMIDS X SUBS ----
# RACE, INSURANCE, BIRTHATTEND, AGE DISABILITY
r_svysummary(by = "DISABILITY",
             include = "ANYMISTREAT")

# FIG 2.17 MISTREAT TYPE ----
r_svysummary(include = "ANYMISTREAT_MW", 
             data = filter(LTM_dsn, BIRTHATTEND2 == "All Doctors"))

# FIG 2.18 INTENDED LOCALE ----
# INTENDLOCALE
r_svysummary(include = "INTENDLOCALE", 
             data = filter(LTM_dsn, INTENDLOCALE != "I’d prefer not to answer" & 
                             INTENDLOCALE != "Yes"))
# RACE INSURANCE DISABILITY PARITY URBANICITY2
r_svysummary(#by = "RACE", 
  include = "INTENDLOCALE_R", 
  data = filter(LTM_dsn, INTENDLOCALE_R != "PNTA"))

# INTERVAL ----
table(LTM_final$INTERVAL)

count_svysummary(include = c("INTERVAL"), 
             data = filter(LTM_dsn, EMPLOY == "Yes, by someone else"))

r_svysummary(include = c("INTERVAL_NUM_R"), 
                 data = filter(LTM_dsn, EMPLOY == "Yes, by someone else"))


# RACE INSURANCE DISABILITY RESPONSIBTIER

r_svysummary(by = "RACE", 
             include = c("INTERVAL"), 
             data = filter(LTM_dsn, EMPLOY == "Yes, by someone else"))

# up until a week (1 - 7), later (8+)
r_svysummary(by = "RACE", 
             include = c("INTERVAL_7days"), 
             data = filter(LTM_dsn, EMPLOY == "Yes, by someone else"))

r_svysummary(include = "INTERVAL0", 
             data = filter(LTM_dsn, EMPLOY == "Yes, by someone else"))



