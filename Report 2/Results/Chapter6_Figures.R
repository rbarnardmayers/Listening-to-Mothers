source("~/Documents/2025-2026/LTM/Listening-to-Mothers/Report 2/Cleaning/ApplyDictionary2.R")
source("~/Documents/2025-2026/LTM/Listening-to-Mothers/Fig_Helpful_Functions.R")


# WIC trajectory
table(LTM_final$WICANY)

r_svysummary(#by = "RACE", 
             include = "WIC_TREND")

# RESOURCE VALUE
r_svysummary(include = c('RESOURCEVALUE_A1', 'RESOURCEVALUE_A2', 'RESOURCEVALUE_A3',
                         'RESOURCEVALUE_A4', 'RESOURCEVALUE_A5', 'RESOURCEVALUE_A6',
                         'RESOURCEVALUE_A7', 'RESOURCEVALUE_A8', 'RESOURCEVALUE_A9',
                         'RESOURCEVALUE_A10','RESOURCEVALUE_A11','RESOURCEVALUE_A12'))


r_svysummary(include = c('RESOURCEVALUE2_A1', 'RESOURCEVALUE2_A2', 'RESOURCEVALUE2_A3',
                         'RESOURCEVALUE2_A4', 'RESOURCEVALUE2_A5', 'RESOURCEVALUE2_A6',
                         'RESOURCEVALUE2_A7', 'RESOURCEVALUE2_A8', 'RESOURCEVALUE2_A9',
                         'RESOURCEVALUE2_A10'))

r_svysummary(include = c('RESOURCETRUST_A1', 'RESOURCETRUST_A2', 'RESOURCETRUST_A3', 
                         'RESOURCETRUST_A4', 'RESOURCETRUST_A5', 'RESOURCETRUST_A6',
                         'RESOURCETRUST_A7', 'RESOURCETRUST_A8', 'RESOURCETRUST_A9',
                         'RESOURCETRUST_A10', 'RESOURCETRUST_A11', 'RESOURCETRUST_A12',
                         'RESOURCETRUST_A13', 'RESOURCETRUST_A14', 'RESOURCETRUST_A15', 
                         'RESOURCETRUST_A16', 'RESOURCETRUST_A17', 'RESOURCETRUST_A18',
                         'RESOURCETRUST_A19', 'RESOURCETRUST_A20'))


r_svysummary(include = "ANYCOVIDVAC")


# BF FOR ----

count_svysummary(include = "FEED1WEEK_ONLY",
                 data = filter(LTM_dsn, TIME_SINCE_BIRTH_MONTH >= 6))
# 1933868.3065
# staisfied overall: 704818.9523/1933868.3065
# 0.3644607
count_svysummary(include = "BFEXCSAT",
                 data = filter(LTM_dsn, TIME_SINCE_BIRTH_MONTH >= 6))
# yes: 677604.4643/1933868.3065
# 0.3503881

count_svysummary(include = "BFEXCSAT", 
                 data = filter(LTM_dsn, 
                               TIME_SINCE_BIRTH_MONTH >= 6 & 
                                 BFEXC_R2c %in% c('0','1','2','3','4','5')))
# yes: 202862.5015/1933868.3065
# 0.1048999
count_svysummary(include = "BFEXCSAT", 
                 data = filter(LTM_dsn, 
                               TIME_SINCE_BIRTH_MONTH >= 6 & 
                                 BFEXC_R2c %in% c('6', '7','8', '9', '10', '11', 
                                                  '12', '13', '14', '15', '16')))
# yes: 334821.6617/1933868.3065
# 0.1731357

# Any BF
count_svysummary(include = "FEED1WEEKC1",
                 data = filter(LTM_dsn, TIME_SINCE_BIRTH_MONTH >= 12 & 
                                 Q2FIELD == "Standalone"))
# 314650.9894
# satisfied overall 196210.9265
count_svysummary(include = "BFANYSAT", 
                 data = filter(LTM_dsn, TIME_SINCE_BIRTH_MONTH >= 12 & 
                                 Q2FIELD == "Standalone"))
# satisfied : 149304.6486/314650.9894
# 0.4745088

count_svysummary(include = "BFANYSAT", 
                 data = filter(LTM_dsn, TIME_SINCE_BIRTH_MONTH >= 12 & 
                                 Q2FIELD == "Standalone" &
                                 BFANY_R %in% c('1','2','3','4','5','6','7','8',
                                                '9','10','11','12')))
# yes: 109987.0723/314650.9894
# 0.3495526
# 171 people 

count_svysummary(include = "BFANYSAT", 
                 data = filter(LTM_dsn, TIME_SINCE_BIRTH_MONTH >= 12 & 
                                 Q2FIELD == "Standalone" & 
                                 BFANY_R %in% c('13', '14', '15', '16', '17', 
                                                '18', '19', '20', '21', '22', 
                                                '24', '25', '26', '30', '36')))
# 35633.9712 /314650.9894
# 11% 
# 45 people


