source("~/Documents/2025-2026/LTM/Listening-to-Mothers/Report 2/Cleaning/ApplyDictionary2.R")
source("~/Documents/2025-2026/LTM/Listening-to-Mothers/Fig_Helpful_Functions.R")

# FIG 4.1 INTERVAL ----
r_svysummary(include = "INTERVAL_NUM_R", 
             data = filter(LTM_dsn, EMPLOY %in% c("Yes, by someone else", "Yes, self-employed")))
# FIG 4.2 INTERVALSUBS ----
# RACE INSURANCE
r_svysummary(by = "RACE", 
             include = "INTERVAL_7days", 
             data = filter(LTM_dsn, EMPLOY %in% c("Yes, by someone else", "Yes, self-employed")))
# FIG 4.3 PTLEAVE ----
# PTLEAVE
r_svysummary(by = "MARRIED",
             include = "PTLEAVE", 
             data = filter(LTM_dsn, EMPLOY %in% c("Yes, by someone else", 
                                                  "Yes, self-employed")))

# FIG 4.4 WEEKS OF LEAVE ----
# r_svysummary(include = c('FLEXLEAVE', 'SICKLEAVE', 'VACLEAVE', 
#                          'STDLEAVE', 'PAIDLEAVETIME', 'PAIDLEAVETOTAL_R'), 
#              data = filter(LTM_dsn, PTLEAVE == "Yes"))

r_svysummary(include ="PAIDLEAVETOTAL_R_CAT", 
             data = filter(LTM_dsn, PTLEAVE == "Yes" & 
                             PAIDLEAVETOTAL_R_CAT != "None"))

# FIG 4.5 MATLEAVE ----
r_svysummary(include = c("MATLEAVEC1","MATLEAVEC2","MATLEAVEC3",
                         "MATLEAVEC4","MATLEAVEC5","MATLEAVEC6",
                         "MATLEAVEC7"), 
             data = filter(LTM_dsn, PTLEAVE == "Yes"))

# FIG 4.6 MATHOSP_PAIDLEAVE ----
# PAIDBENPN PTLEAVE
r_svysummary(by = "PTLEAVE",
             include = c("MATHOSP_ANY", "MATHOSPC2", "MATHOSPC3"))

# FIG 4.7 STDLEAVE1 & FMLA ----
r_svysummary(include = c("STDLEAVE1_R", "PAIDLEAVEPAY_R"), 
             data = filter(LTM_dsn, MATLEAVEC4 != "Not selected"))




# FIG 4.8 DUTIES ----
r_svysummary(include = "DUTIES", 
             data = filter(LTM_dsn, EMPLOY %in% c("Yes, by someone else",
                                                  "Yes, self-employed ") & 
                             Q2FIELD == "Original Fielding"))
r_svysummary(by = "EMPLOY",
             include = "DUTIES", 
             data = filter(LTM_dsn, EMPLOY %in% c("Yes, by someone else",
                                                  "Yes, self-employed ")))

# FIG 4.9 PARTEMPLOY ----
# INSURANCE RACE
r_svysummary(by = "RACE", 
             include = "PARTEMPLOY",
             data = filter(LTM_dsn, MARRIED %in% c("Married", "Committed Partner") & 
                             PARTEMPLOY != "I’d prefer not to answer"))

# FIG 4.10 PARTLEAVETYPE ----
# PARTEMPLOY PARTCURREMPLOY
r_svysummary(include = "PARTLEAVE_CAT", 
             data = filter(LTM_dsn, PARTLEAVE1 %in% c("Completely paid", 
                                                      "My spouse or partner used both paid and unpaid leave") & 
                             Q2FIELD != "Standalone" & 
                             PARTEMPLOY %in% c("Yes, by someone else", 
                                               "Yes, self-employed")))

r_svysummary(include = "PARTLEAVE",
             data = filter(LTM_dsn, 
                           PARTLEAVE1 == "Completely unpaid" &
                           #PARTLEAVE1 %in% c("Completely paid", 
                           #"My spouse or partner used both paid and unpaid leave") & 
                           Q2FIELD != "Standalone" & 
                             PARTEMPLOY %in% c("Yes, by someone else", 
                                               "Yes, self-employed")))
r_svysummary(include = c("PARTLEAVETYPEC1","PARTLEAVETYPEC2","PARTLEAVETYPEC3",
                         "PARTLEAVETYPEC4","PARTLEAVETYPEC5","PARTLEAVETYPEC6",
                         "PARTLEAVETYPEC7"),
             data = filter(LTM_dsn, PARTLEAVE1 %in% c("Completely paid",
                                                      "My spouse or partner used both paid and unpaid leave") &
                             Q2FIELD != "Standalone" &
                             PARTEMPLOY %in% c("Yes, by someone else", "Yes, self-employed")))


# Among no mat leave programs
r_svysummary(include = c("PARTLEAVE_ONLY", "PARTLEAVE_SUM", 
                         "PARTLEAVETYPEC1","PARTLEAVETYPEC2","PARTLEAVETYPEC3",
                         "PARTLEAVETYPEC4","PARTLEAVETYPEC5","PARTLEAVETYPEC6",
                         "PARTLEAVETYPEC7"), 
             data = filter(LTM_dsn, PARTLEAVE1 %in% c("Completely paid",
                                                      "My spouse or partner used both paid and unpaid leave") & 
                             PARTEMPLOY == "Yes, by someone else" &
                             PARTLEAVETYPEC5 != "Paid parental leave (other than sick, vacation, flex, or short-term disability time)"))

# Among  mat leave programs
r_svysummary(include = c("PARTLEAVE_ONLY", "PARTLEAVE_SUM", 
                         "PARTLEAVETYPEC1","PARTLEAVETYPEC2","PARTLEAVETYPEC3",
                         "PARTLEAVETYPEC4","PARTLEAVETYPEC5","PARTLEAVETYPEC6",
                         "PARTLEAVETYPEC7"), 
             data = filter(LTM_dsn, PARTLEAVE1 %in% c("Completely paid",
                                                      "My spouse or partner used both paid and unpaid leave") & 
                             PARTCURREMPLOY == "Yes, by someone else" &
                             PARTLEAVETYPEC5 == "Paid parental leave (other than sick, vacation, flex, or short-term disability time)"))

# FIG 4.11 ELSELEAVE ----
r_svysummary(include = "ELSELEAVE", 
             data = filter(LTM_dsn, ELSELEAVE != "I’d prefer not to answer"))

r_svysummary(include = "ELSELEAVE1_R",
             data = filter(LTM_dsn, ELSELEAVE  == "Yes"))

r_svysummary(include = "xELSELEAVE2",
             data = filter(LTM_dsn, ELSELEAVE  == "Yes"))

r_svysummary(include = "ELSELEAVE3",
             data = filter(LTM_dsn, ELSELEAVE  == "Yes"))
# FIG 4.12 IDEALLEAVE ----
r_svysummary(include = c("IDEALLEAVE_R", "IDEALLEAVE1_R"), 
             data = filter(LTM_dsn, 
                           !is.na(IDEALLEAVE) & 
                             IDEALLEAVE != "I'd prefer not to answer" & 
                             Q2FIELD == "Original Fielding"))

# IDEALLEAVE_xR IDEALLEAVE1_xR
r_svysummary(include = "IDEALLEAVE1_xR", 
             data = filter(LTM_dsn, 
                           Q2FIELD == "Original Fielding"))

# FIG 4.13 REASONEMPLOY ----
r_svysummary(include = c("REASONEMPLOYC1","REASONEMPLOYC2","REASONEMPLOYC3",
                         "REASONEMPLOYC4","REASONEMPLOYC5","REASONEMPLOYC6",
                         "REASONEMPLOYC7","REASONEMPLOYC8","REASONEMPLOYC9",
                         "REASONEMPLOYC10"),
             data = filter(LTM_dsn, 
                           CURREMPLOY %in% c("Yes, for someone else",
                                             "Yes, I am self-employed")))

# FIG 4.14 EMPLOYBABYAGE ----
r_svysummary(include = "xEMPLOYBABYAGE",
             data = filter(LTM_dsn, FTPTWORK_any == "Employed" &  
                             xEMPLOYBABYAGE != "I'd prefer not to answer"))


# FIG 4.15 SHORTTIMEOFF ----
#MODE1INDEX PHQ4_MH2WK_ANX PHQ4_MH2WK_DEP PHQ4_MH2WK_PSYCH
r_svysummary(#by = "PHQ4_MH2WK_PSYCH",
  include = "EMPLOYBABYAGE_R",
  data = filter(LTM_dsn, FTPTWORK_any == "Employed"))

# RACE, MODE1INDEX, INSURANCE RESPONSIBTIER
r_svysummary(#by = "RESPONSIBTIER",
  include = "EMPLOYBABYAGE_R", 
  data = filter(LTM_dsn, FTPTWORK_any == "Employed"))

r_svysummary(by = "EMPLOYBABYAGE_R" ,
             include = "MODE1INDEX", data = filter(LTM_dsn, EMPLOYCATPP %in% c("Employed full time",
                                                                               "Employed part time")))

# FIG 4.16 TIMEOFF ----
# RACE INSURANCE MODE1INDEX MARRIED
r_svysummary(by =,
             include = "TIMEOFF",
             data = filter(LTM_dsn, CURREMPLOY %in% c("Yes, for someone else", "Yes, I am self-employed")))

# FIG 4.17 REGRET ----
r_svysummary(include = c("REGRETC1", "REGRETC2", "REGRETC3", 
                         "REGRETC4", 'REGRETC5', 'REGRETC6', 
                         'REGRETC7', 'REGRETC8', 'REGRETC9'))

# FIG 4.18 EMPLOYCONTIN ----
r_svysummary(include = 'WHOEMPLOY',
             data = filter(LTM_dsn, EMPLOY %in% c("Yes, by someone else") & 
                             CURREMPLOY %in% c("Yes, for someone else")))

# FIG 4.19 DEPLTE ----
r_svysummary(by = "RACE",
             include = "DEPLETE", 
             data = filter(LTM_dsn, WHOEMPLOY == "The same employer you worked for during your recent pregnancy" & 
                             DEPLETE %in% c("Yes, I had some paid time off", "No, I had used up all my paid time off")))

# FIG 4.20 CURRBEN ----
r_svysummary(include = c("xCURRBEN_A1"),
             data = filter(LTM_dsn, 
                           xCURRBEN_A1 != "I'd prefer not to answer" & 
                             CURREMPLOY %in% c("Yes, for someone else")))

r_svysummary(include = c("xCURRBEN_A2"),
             data = filter(LTM_dsn, 
                           xCURRBEN_A2 != "I'd prefer not to answer" & 
                             CURREMPLOY %in% c("Yes, for someone else")))

r_svysummary(include = c("xCURRBEN_A3"),
             data = filter(LTM_dsn, 
                           xCURRBEN_A3 != "I'd prefer not to answer" & 
                             CURREMPLOY %in% c("Yes, for someone else")))

r_svysummary(include = c("xCURRBEN_A4"),
             data = filter(LTM_dsn, 
                           xCURRBEN_A4 != "I'd prefer not to answer" & 
                             CURREMPLOY %in% c("Yes, for someone else")))

# FIG 4.21 EMPLOYLACT ----
r_svysummary(include = c("EMPLOYLACT"),
             data = filter(LTM_dsn, CURREMPLOY == "Yes, for someone else"))
# FTPTWORK INSURANCE URBANICITY2 DISABILITY2 PTLEAVE
r_svysummary(by = "PTLEAVE",
             include = "EMPLOYLACT2_R",
             data = filter(LTM_dsn, 
                           EMPLOYLACT == "Yes, I needed support for lactation or breastfeeding"))



# FIG 4.22 EMPLOYLACT2 ----
r_svysummary(include = "EMPLOYLACT1",
             data = filter(LTM_dsn, CURREMPLOY == "Yes, for someone else" & 
                             EMPLOYLACT == "Yes, I needed support for lactation or breastfeeding"))

r_svysummary(include = "EMPLOYLACT2",
             data = filter(LTM_dsn, 
                           EMPLOYLACT == "Yes, I needed support for lactation or breastfeeding"))


# FIG 4.23 WORKWHILECARE ----
r_svysummary(include = "WORKWHILECARE", 
             data = filter(LTM_dsn, CURREMPLOY %in% c("Yes, for someone else",
                                                      "Yes, I am self-employed")))


# FIG 4.24 NOTEMPLOY ----
r_svysummary(include = "NOTEMPLOY")
# FIG 4.25 PARTCURREMLPOY3 ----
r_svysummary(#by = "CURREMPLOY", 
  include = "PARTCURREMPLOY3", 
  data = filter(LTM_dsn, 
                CURRREL_R %in% c("Married", "Committed Partner") & 
                  PARTCURREMPLOY %in% c("Yes, by someone else",
                                        "Yes, self-employed") & 
                  PARTCURREMPLOY3 != "I’d prefer not to answer"))

# FIG 4.26 PARTCURREMPLOY2 ----
# RACE FPLPROXY INCCAT INCCAT_R
r_svysummary(by = "INCCAT_R", 
             include = "PARTCURREMPLOY2", 
             data = filter(LTM_dsn, 
                           CURRREL_R %in% c("Married", "Committed Partner") & 
                             PARTCURREMPLOY %in% c("Yes, by someone else",
                                                   "Yes, self-employed") & 
                             PARTCURREMPLOY2 != "I’d prefer not to answer"))

LTM_final %>% subset(CURRREL_R %in% c("Married", "Committed Partner") & 
                       PARTCURREMPLOY %in% c("Yes, by someone else",
                                             "Yes, self-employed") & 
                       PARTCURREMPLOY2 != "I’d prefer not to answer") %>% nrow()


