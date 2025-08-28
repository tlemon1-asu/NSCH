#Getting Started----
#include packages ====
library(tidyverse)
library(haven)
library(readr)
library(labelled)
library(tableone)
library(jstable)
library(survey)
library(kableExtra)
library(flextable)
library(officer)
library(jtools) 
library(huxtable)
library(gtsummary)
library(emmeans)
library(foreign)
library(dplyr)
library(ggplot2)
library(directlabels)
library(ggiraph)
library(ggeffects)
library(ggiraphExtra)
library(questionr) # remotes::install_github("juba/questionr")
library(lspline)  # devtools::install_github("mbojan/lspline", build_vignettes=TRUE)
library(gtsummary) # remotes::install_github("ddsjoberg/gtsummary")
#library(sjPlot) # plot marginal effects ("plot_model" function)     


#set working directory ====
setwd ("/Users/tiffanylemon/Library/CloudStorage/OneDrive-ArizonaStateUniversity/ASU/Research/6. NSCH")

#read in data ====
data_nsch_23 <- as_tibble(read_sas("Data/Revised data/nsch_2023e_topical.sas7bdat")) 
data_nsch_22 <- as_tibble(read_sas("Data/Revised data/nsch_2022e_topical.sas7bdat")) 
data_nsch_21 <- as_tibble(read_sas("Data/Revised data/nsch_2021e_topical.sas7bdat")) 
data_nsch_20 <- as_tibble(read_sas("Data/Revised data/nsch_2020e_topical.sas7bdat"))
data_nsch_19 <- as_tibble(read_sas("Data/Revised data/nsch_2019e_topical.sas7bdat"))
data_nsch_18 <- as_tibble(read_sas("Data/Revised data/nsch_2018e_topical.sas7bdat"))
data_nsch_17 <- as_tibble(read_sas("Data/Revised data/nsch_2017e_topical.sas7bdat"))
data_nsch_16 <- as_tibble(read_sas("Data/Revised data/nsch_2016e_topical.sas7bdat"))

table(data_nsch_16$FIPSST, useNA = "ifany")

data_nsch <- as_tibble(bind_rows(data_nsch_16, data_nsch_17, data_nsch_18, data_nsch_19, 
                                 data_nsch_20, data_nsch_21, data_nsch_22, data_nsch_23))
data_nsch$FWC_comb = (data_nsch$FWC)/8


table(data_nsch$FIPSST, useNA = "ifany")

data_nsch$FIPSST <- as.numeric(data_nsch$FIPSST)

table(data_nsch$TOTKIDS_R)
#recode and label values of data ====
   
    #mutate variables 
    data_nsch <- data_nsch |>
                 mutate(
                   
                   year_new = case_when(
                     YEAR == "2016" ~ 0,
                     YEAR == "2017" ~ 1,
                     YEAR == "2018" ~ 2,
                     YEAR == "2019" ~ 3,
                     YEAR == "2020" ~ 4,
                     YEAR == "2021" ~ 5,
                     YEAR == "2022" ~ 6,
                     YEAR == "2023" ~ 7,
                     TRUE ~ NA),
                   
     #OUTCOME      #adult physical health
                   a1_physhealth_v1 = case_when(
                     A1_PHYSHEALTH %in% c(1, 2, 3) ~ 0,
                     A1_PHYSHEALTH %in% c(4,5) ~ 1,
                     TRUE ~ NA),
                   a1_physhealth_cat = case_when(
                     a1_physhealth_v1 == 0 ~ "Excellent, very good, good",
                     a1_physhealth_v1 == 1 ~ "Poor, fair",
                     TRUE ~ NA_character_),
                   
                   a1_physhealth_fullcat = case_when(
                     A1_PHYSHEALTH == 1 ~ "Excellent",
                     A1_PHYSHEALTH == 2 ~ "Very good",
                     A1_PHYSHEALTH == 3 ~ "Good",
                     A1_PHYSHEALTH == 4 ~ "Fair",
                     A1_PHYSHEALTH == 5 ~ "Poor",
                     TRUE ~ NA_character_),
                   
                   a2_physhealth_v1 = case_when(
                     A2_PHYSHEALTH %in% c(1, 2, 3) ~ 0,
                     A2_PHYSHEALTH %in% c(4,5) ~ 1,
                     TRUE ~ NA),
                   a2_physhealth_cat = case_when(
                     a2_physhealth_v1 == 0 ~ "Excellent, very good, good",
                     a2_physhealth_v1 == 1 ~ "Poor, fair",
                     TRUE ~ NA_character_),
                   
                   #adult mental health
                   a1_menthealth_v1 = case_when(
                     A1_MENTHEALTH %in% c(1, 2, 3) ~ 0,
                     A1_MENTHEALTH %in% c(4,5) ~ 1,
                     TRUE ~ NA),
                   a1_menthealth_cat = case_when(
                     a1_menthealth_v1 == 0 ~ "Excellent, very good, good",
                     a1_menthealth_v1 == 1 ~ "Poor, fair",
                     TRUE ~ NA_character_),
                   
                   a1_menthealth_fullcat = case_when(
                     A1_MENTHEALTH == 1 ~ "Excellent",
                     A1_MENTHEALTH == 2 ~ "Very good",
                     A1_MENTHEALTH == 3 ~ "Good",
                     A1_MENTHEALTH == 4 ~ "Fair",
                     A1_MENTHEALTH == 5 ~ "Poor",
                     TRUE ~ NA_character_),
                   
                   a2_menthealth_v1 = case_when(
                     A2_MENTHEALTH %in% c(1, 2, 3) ~ 0,
                     A2_MENTHEALTH %in% c(4,5) ~ 1,
                     TRUE ~ NA),
                   a2_menthealth_cat = case_when(
                     a2_menthealth_v1 == 0 ~ "Excellent, very good, good",
                     a2_menthealth_v1 == 1 ~ "Poor, fair",
                     TRUE ~ NA_character_),
                   
      #EXPOSURE   #Avoid changing jobs to maintain health insurance
                   avoidchg_v1 = case_when(
                     AVOIDCHG == 2 ~ 0,
                     AVOIDCHG == 1 ~ 1,
                     TRUE ~ NA),
                   avoidchg_cat = case_when(
                     avoidchg_v1 == 0 ~ "No",
                     avoidchg_v1 == 1 ~ "Yes",
                     TRUE ~ NA_character_),
                   
                
                  
                  #What type of insurance, if any, did the child have at the time of the survey?
                  ins_type_v1 = case_when(
                    INSTYPE == 5 ~ 0,
                    INSTYPE == 1 ~ 1, 
                    INSTYPE == 2 ~ 2,
                    INSTYPE == 3 ~ 3,
                    TRUE ~ NA),
                  ins_type_cat = case_when(
                    ins_type_v1 == 0 ~ "Uninsured",
                    ins_type_v1 == 1 ~ "Public health insurance only",
                    ins_type_v1 == 2 ~ "Private health insurance only",
                    ins_type_v1 == 3 ~ "Public and private insurance",
                    TRUE ~ NA_character_),
                  
                  #Is this child currently covered by health insurance or health coverage plans?
                  curr_ins_v1 = case_when(
                     CURRINS == 2 ~ 0,
                     CURRINS == 1 ~ 1,
                    TRUE ~ NA),
                  curr_ins_cat = case_when(
                    curr_ins_v1 == 0 ~ "Currently uninsured",
                    curr_ins_v1 == 1 ~ "Currently insured",
                    TRUE ~ NA_character_),
      
                  #Is this child CURRENTLY covered by any of the following types of health insurance or health coverage plans?
                  emp_ins_v1 = case_when(
                      K12Q03 == 2 ~ 0,
                      K12Q03 == 1 ~ 1, 
                    TRUE ~ NA),
                  emp_ins_cat = case_when(
                    emp_ins_v1 == 0 ~ "No",
                    emp_ins_v1 == 1 ~ "Yes",
                    emp_ins_v1 == 2 ~ "Private health insurance only",
                    emp_ins_v1 == 3 ~ "Public and private insurance",
                    TRUE ~ NA_character_), 
                   
      
                  #What is this child's race?
                  race_all_v1 = case_when(
                    SC_RACE_R == 1 ~ 0,
                    SC_RACE_R == 2 ~ 1,
                    SC_RACE_R == 3 ~ 2,
                    SC_RACE_R == 4 ~ 3,
                    SC_RACE_R == 5 ~ 4,
                    SC_RACE_R == 7 ~ 5,
                    TRUE ~ NA),
                  race_all_cat = case_when(
                    race_all_v1 == 0 ~ "White alone",
                    race_all_v1 == 1 ~ "Black or African-American alone",
                    race_all_v1 == 2 ~ "American Indian or Alaska Native alone",
                    race_all_v1 == 3 ~ "Asian alone",
                    race_all_v1 == 4 ~ "Native Hawaiian and Other Pacific Islander alone",
                    race_all_v1 == 5 ~ "Two or more races",
                    TRUE ~ NA_character_),
      
                  #Is this child of Hispanic, Latino, or Spanish origin?
                  hisp_v1 = case_when(
                    SC_HISPANIC_R == 2 ~ 0,
                    SC_HISPANIC_R == 1 ~ 1,
                    TRUE ~ NA),
                  hisp_cat = case_when(
                    hisp_v1 == 0 ~ "Not Hispanic or Latino origin",
                    hisp_v1 == 1 ~ "Hispanic or Latino origin",
                    TRUE ~ NA_character_),
      
                  #What is the family structure that this child lives in?
                 famstruct_v1 = case_when(
                    FAMILY %in% c(1,2) ~ 0,
                    FAMILY %in% c(3,4) ~ 1,
                    FAMILY %in% c(5,6) ~ 2,
                    FAMILY %in% c(7, 8, 9) ~ 3,
                    FAMILY_R %in% c(1,2) ~ 0,
                    FAMILY_R %in% c(3,4) ~ 1,
                    FAMILY_R %in% c(5,6) ~ 2,
                    FAMILY_R %in% c(7,8) ~ 3,
                    TRUE ~ NA),

                  famstruct_cat = case_when(
                    famstruct_v1 == 0 ~ "Two biological/adoptive parents",
                    famstruct_v1 == 1 ~ "Two parents, at least one not biological/adoptive",
                    famstruct_v1 == 2 ~ "Single parent (mother or father)",
                    #famstruct_v1 == 3 ~ "Grandparent household", took out to harmonize with 2016 data
                    famstruct_v1 == 3 ~ "Other family type",
                    TRUE ~ NA_character_),
     
     
              
                  #Medicaid nonexpansion state?
                  nonexpan_state_v1 = case_when(
                    FIPSST %in% c(01, 12, 13, 20, 28, 45, 47, 48, 55, 56) ~ 1,
                    TRUE ~ 0),
                  nonexpan_state_cat = case_when(
                    nonexpan_state_v1 == 1 ~ "Non-expansion state",
                    nonexpan_state_v1 == 0 ~ "Expansion state",
                    TRUE ~ NA_character_),
      
      
                  #US Census Regions
                  region_v1 = case_when(
                    FIPSST %in% c(09, 23, 25, 33, 44, 50, 34, 36, 42) ~ 0, #Northeast
                    FIPSST %in% c(18, 17, 26, 39, 55, 19, 20, 27, 29,
                                  31, 38, 46) ~ 1, #Midwest
                    FIPSST %in% c(10, 11, 12, 13, 24, 37, 45, 51, 54,
                                  01, 21, 28, 47, 05, 22, 40, 48) ~ 2, #South
                    FIPSST %in% c(04, 08, 16, 35, 30, 49, 32, 56, 02, 06,
                                  15, 41, 53) ~ 3, #West
                    TRUE ~ NA),
      
                  region_cat = case_when(
                    region_v1 == 0 ~ "Northeast",
                    region_v1 == 1 ~ "Midwest",
                    region_v1 == 2 ~ "South",
                    region_v1 == 3 ~ "West",
                    TRUE ~ NA_character_),
              
      
                  #Rural/Urban
                  rural_v1 = case_when(
                    METRO_YN == 1 ~ 0,
                    METRO_YN == 2 ~ 1,
                    TRUE ~ NA),
                  rural_cat = case_when(
                    rural_v1 == 1 ~ "Yes",
                    rural_v1 == 0 ~ "No",
                    TRUE~ NA_character_),
                  
      
                  #REMOVED: Only among children not born in US: How long has this child been living in the US?
                  liveUS_yr_v1 =  LIVEUSA_YR,
      
                  born_outUS_v1 = case_when(
                    BORNUSA == 1 ~ 0,
                    BORNUSA == 2 ~ 1,
                    TRUE ~ NA),
                  born_outUS_cat = case_when(
                    born_outUS_v1 == 1 ~ "Yes",
                    born_outUS_v1 == 0 ~ "No",
                    TRUE~ NA_character_),
                  
                  
                  #How many people are living or staying at this address?
                        #Do not inlcue anyone who is living elsewhere for more than two months (college, armed forces)
                  hh_num_v1 = HHCOUNT,
      
                  #How many children in household?
                  tot_kids_v1 = case_when(
                    TOTKIDS_R == 1 ~ 0,
                    TOTKIDS_R == 2 ~ 1, 
                    TOTKIDS_R == 3 ~ 2, 
                    TOTKIDS_R == 4 ~ 3,
                    TRUE ~ NA),
                  tot_kids_cat = case_when(
                    tot_kids_v1 == 0 ~ "One",
                    tot_kids_v1 == 1 ~ "Two",
                    tot_kids_v1 == 2 ~ "Three",
                    tot_kids_v1 == 3 ~ "Four",
                    TRUE ~ NA_character_),
                  
                    #Age of child
                    ch_age_yr_v1 = SC_AGE_YEARS,
     
              
                  
                  #Count of children by ages in household
                  totage_0_5_v1 = TOTAGE_0_5,
                  totage_6_11_v1 = TOTAGE_6_11,
                  totage_12_17_v1 = TOTAGE_12_17,
                  
                  
                  #Age of child in 5 age groups
                  agecat_5_v1 = case_when(
                    SC_AGE_YEARS %in% c(0,1,2,3) ~ 0,
                    SC_AGE_YEARS %in% c(4,5,6,7) ~ 1,
                    SC_AGE_YEARS %in% c(8,9,10,11) ~ 2,
                    SC_AGE_YEARS %in% c(12,13,14) ~ 3,
                    SC_AGE_YEARS %in% c(15,16,17) ~ 4,
                    TRUE ~ NA),
                  agecat_5_cat = case_when(
                    agecat_5_v1 == 0 ~ "0-3 years old",
                    agecat_5_v1 == 1 ~ "4-7 years old",
                    agecat_5_v1 == 2 ~ "8-11 years old",
                    agecat_5_v1 == 3 ~ "12-14 years old",
                    agecat_5_v1 == 4 ~ "15-17 years old",
                    TRUE ~ NA_character_),
              
                   #What is your sex?
                   sex_v1 = case_when(
                     SC_SEX == 1 ~ 0,
                     SC_SEX == 2 ~ 1,
                     TRUE ~ NA),
                   sex_cat = case_when(
                     sex_v1 == 0 ~ "Male",
                     sex_v1 == 1 ~ "Female",
                     TRUE ~ NA_character_),
     
     
                  #Adults in home
                   
                  
                  #What is your sex?
                  a1_sex_v1 = case_when(
                    A1_SEX == 1 ~ 0,
                    A1_SEX == 2 ~ 1,
                    TRUE ~ NA),
                  a1_sex_cat = case_when(
                    a1_sex_v1 == 0 ~ "Male",
                    a1_sex_v1 == 1 ~ "Female",
                    TRUE ~ NA_character_),
                  
                  #What is your sex?
                  a2_sex_v1 = case_when(
                    A2_SEX == 1 ~ 0,
                    A2_SEX == 2 ~ 1,
                    TRUE ~ NA),
                  a2_sex_cat = case_when(
                    a2_sex_v1 == 0 ~ "Male",
                    a2_sex_v1 == 1 ~ "Female",
                    TRUE ~ NA_character_),
                  
                  #Where was this caregiver born?
                  a1_born_v1 = case_when(
                    A1_BORN == 1 ~ 0,
                    A1_BORN == 2 ~ 1, 
                    TRUE ~ NA),
                  a1_born_cat = case_when(
                    a1_born_v1 == 0 ~ "In the United States",
                    a1_born_v1 == 1 ~ "Outside of the United States",
                    TRUE ~ NA_character_),
                  
                  #Where was this caregiver born?
                  a2_born_v1 = case_when(
                    A2_BORN == 1 ~ 0,
                    A2_BORN == 2 ~ 1, 
                    TRUE ~ NA),
                  a2_born_cat = case_when(
                    a2_born_v1 == 0 ~ "In the United States",
                    a2_born_v1 == 1 ~ "Outside of the United States",
                    TRUE ~ NA_character_),
                  
                  #Which of the following best describes this caregiver's current employment status?
                  #Collapsed the following categories to not employed: not employed regardless of looking for job and working without pay
                  a1_employed_v1 = case_when(
                    A1_EMPLOYED == 1 ~ 0,
                    A1_EMPLOYED == 2 ~ 1, 
                    A1_EMPLOYED %in% c(3, 4, 5) ~ 2,
                    TRUE ~ NA),
                  a1_employed_cat = case_when(
                    a1_employed_v1 == 0 ~ "Employed full-time",
                    a1_employed_v1 == 1 ~ "Employed part-time",
                    a1_employed_v1 == 2 ~ "Not employed",
                    TRUE ~ NA_character_),
                  
                  #Which of the following best describes this caregiver's current employment status?
                  #Collapsed the following categories to not employed: not employed regardless of looking for job and working without pay
                  a2_employed_v1 = case_when(
                    A2_EMPLOYED == 1 ~ 0,
                    A2_EMPLOYED == 2 ~ 1, 
                    A2_EMPLOYED %in% c(3, 4, 5) ~ 2,
                    TRUE ~ NA),
                  a2_employed_cat = case_when(
                    a2_employed_v1 == 0 ~ "Employed full-time",
                    a2_employed_v1 == 1 ~ "Employed part-time",
                    a2_employed_v1 == 2 ~ "Not employed",
                    TRUE ~ NA_character_),
      
                #Household employment status
                employed_house_v1 = case_when(
                  a2_employed_v1 == 8 ~ a1_employed_v1,
                  a1_employed_v1 == 0 | a2_employed_v1 == 0 ~ 0,
                  a1_employed_v1 == 1 | a2_employed_v1 == 1 ~ 1, 
                  a1_employed_v1 == 2 & a2_employed_v1 == 2 ~ 2,
                  TRUE ~ NA),
                
                employed_house_cat = case_when(
                  employed_house_v1 == 0 ~ "At least one adult full-time",
                  employed_house_v1 == 1 ~ "At least one adult part-time",
                  employed_house_v1 == 2 ~ "All adults unemployed",
                  TRUE~ NA_character_),
                
                  
                  #What is the highest grade or level of school this caregiver has completed?
                  a1_grade_v1 = case_when(
                    A1_GRADE == 1 ~ 0,
                    A1_GRADE == 2 ~ 1,
                    A1_GRADE == 3 ~ 2,
                    A1_GRADE == 4 ~ 3,
                    A1_GRADE == 5 ~ 4, 
                    A1_GRADE == 6 ~ 5,
                    A1_GRADE == 7 ~ 6,
                    A1_GRADE == 8 ~ 7,
                    A1_GRADE == 9 ~ 8,
                    TRUE ~ NA),
                  a1_grade_cat = case_when(
                    a1_grade_v1 == 0 ~ "8th grade or less",
                    a1_grade_v1 == 1 ~ "9th-12th grade; No diploma",
                    a1_grade_v1 == 2 ~ "High school graduate or GED completed",
                    a1_grade_v1 == 3 ~ "Completed a vocational, trade, or business school program",
                    a1_grade_v1 == 4 ~ "Some college credit, but no degree",
                    a1_grade_v1 == 5 ~ "Associate degree (AA, AS)",
                    a1_grade_v1 == 6 ~ "Bachelor's degree (BA, BS, AB)",
                    a1_grade_v1 == 7 ~ "Master's degree (MA, MS, MSW, MBA)",
                    a1_grade_v1 == 8 ~ "Doctorate (PhD, EdD) or professional degree (MD, DDS, DVM, JD)",
                    TRUE ~ NA_character_),
      
                    a1_grade_v2 = case_when(
                      A1_GRADE %in% c(1,2) ~ 0,
                      A1_GRADE == 3 ~ 1,
                      A1_GRADE %in% c(4, 5) ~ 2,
                      A1_GRADE %in% c(6,7) ~ 3,
                      A1_GRADE %in% c(8,9) ~ 4, 
                      TRUE ~ NA),
                    a1_grade_cat2 = case_when(
                      a1_grade_v2 == 0 ~ "Less than high school",
                      a1_grade_v2 == 1 ~ "High school",
                      a1_grade_v2 == 2 ~ "Vocational, trade, or some college",
                      a1_grade_v2 == 3 ~ "Associates or Bachelors degree",
                      a1_grade_v2 == 4 ~ "Graduate or professional degree",
                      TRUE ~ NA_character_),
                  
                  #What is the highest grade or level of school this caregiver has completed?
                  a2_grade_v1 = case_when(
                    A2_GRADE == 1 ~ 0,
                    A2_GRADE == 2 ~ 1,
                    A2_GRADE == 3 ~ 2,
                    A2_GRADE == 4 ~ 3,
                    A2_GRADE == 5 ~ 4, 
                    A2_GRADE == 6 ~ 5,
                    A2_GRADE == 7 ~ 6,
                    A2_GRADE == 8 ~ 7,
                    A2_GRADE == 9 ~ 8,
                    TRUE ~ NA),
                  a2_grade_cat = case_when(
                    a2_grade_v1 == 0 ~ "8th grade or less",
                    a2_grade_v1 == 1 ~ "9th-12th grade; No diploma",
                    a2_grade_v1 == 2 ~ "High school graduate or GED completed",
                    a2_grade_v1 == 3 ~ "Completed a vocational, trade, or business school program",
                    a2_grade_v1 == 4 ~ "Some college credit, but no degree",
                    a2_grade_v1 == 5 ~ "Associate degree (AA, AS)",
                    a2_grade_v1 == 6 ~ "Bachelor's degree (BA, BS, AB)",
                    a2_grade_v1 == 7 ~ "Master's degree (MA, MS, MSW, MBA)",
                    a2_grade_v1 == 8 ~ "Doctorate (PhD, EdD) or professional degree (MD, DDS, DVM, JD)",
                    TRUE ~ NA_character_),
     
                  #Combined adult grade
                   grade_v1 = case_when(
                     HIGRADE_TVIS== 1 ~ 0,
                     HIGRADE_TVIS== 2 ~ 1,
                     HIGRADE_TVIS== 3 ~ 2,
                     HIGRADE_TVIS== 4 ~ 3,
                     TRUE ~ NA),
                  grade_cat = case_when(
                    grade_v1 == 0 ~ "Less than high school",
                    grade_v1 == 1 ~ "High school or GED",
                    grade_v1 == 2 ~ "Some college or technical school",
                    grade_v1 == 3 ~ "College degree or higher",
                     TRUE ~ NA_character_),
     
                  #Adult count
                  adult_count_v1 = case_when(
                    A1_RELATION %in% c(1,2,3,4,5,6,7,8) & A2_RELATION %in% c(1,2,3,4,5,6,7,8) ~ 0,
                    A1_RELATION %in% c(1,2,3,4,5,6,7,8) & A2_RELATION == 99 ~ 1,
                    A1_RELATION == 99 & A2_RELATION %in% c(1,2,3,4,5,6,7,8) ~ 2,
                    A1_RELATION == 99 & A2_RELATION == 99 ~ 3,
                    TRUE ~ NA),
                  
                  adult_count_cat = case_when(
                    adult_count_v1 ==0 ~ "Two caregivers",
                    adult_count_v1 ==1 ~ "One caregiver (A1)",
                    adult_count_v1 ==2 ~ "One caregiver (A2)",
                    adult_count_v1 ==3 ~ "No response for either caregiver",
                    TRUE ~ NA_character_),
                
                  
                  #What is this caregiver's marital status?
                  a1_marital_v1 = case_when(
                    A1_MARITAL== 1 ~ 0,
                    A1_MARITAL== 2 ~ 1,
                    A1_MARITAL== 3 ~ 2,
                    A1_MARITAL== 4 ~ 3,
                    A1_MARITAL== 5 ~ 4,
                    A1_MARITAL== 6 ~ 5,
                    TRUE ~ NA),
                  a1_marital_cat = case_when(
                    a1_marital_v1 == 0 ~ "Married",
                    a1_marital_v1 == 1 ~ "Not married, but living with a partner",
                    a1_marital_v1 == 2 ~ "Never married",
                    a1_marital_v1 == 3 ~ "Divorced",
                    a1_marital_v1 == 4 ~ "Separated",
                    a1_marital_v1 == 5 ~ "Widowed",
                    TRUE ~ NA_character_),
      
                  a1_marital_v2 = case_when(
                    A1_MARITAL== 1 ~ 0,
                    A1_MARITAL== 2 ~ 1,
                    A1_MARITAL %in% c(3,4,5,6) ~ 2,
                    TRUE ~ NA),
                  a1_marital_cat2 = case_when(
                    a1_marital_v2 == 0 ~ "Married",
                    a1_marital_v2 == 1 ~ "Not married, but living with a partner",
                    a1_marital_v2 == 2 ~ "Single",
                    TRUE ~ NA_character_),
                  
                  
                  #What is this caregiver's marital status?
                  a2_marital_v1 = case_when(
                    A2_MARITAL== 1 ~ 0,
                    A2_MARITAL== 2 ~ 1,
                    A2_MARITAL== 3 ~ 2,
                    A2_MARITAL== 4 ~ 3,
                    A2_MARITAL== 5 ~ 4,
                    A2_MARITAL== 6 ~ 5,
                    TRUE ~ NA),
                  a2_marital_cat = case_when(
                    a2_marital_v1 == 0 ~ "Married",
                    a2_marital_v1 == 1 ~ "Not married, but living with a partner",
                    a2_marital_v1 == 2 ~ "Never married",
                    a2_marital_v1 == 3 ~ "Divorced",
                    a2_marital_v1 == 4 ~ "Separated",
                    a2_marital_v1 == 5 ~ "Widowed",
                    TRUE ~ NA_character_),
                  
                  #How are you related to this child?
                  a1_relation_v1 = case_when(
                    A1_RELATION == 1 ~ 0,
                    A1_RELATION == 2 ~ 1,
                    A1_RELATION == 3 ~ 2,
                    A1_RELATION == 4 ~ 3,
                    A1_RELATION == 6 ~ 4,
                    A1_RELATION == 7 ~ 5,
                    TRUE ~ NA),
                  a1_relation_cat = case_when(
                    a1_relation_v1 == 0 ~ "Biological parent or adoptive parent",
                    a1_relation_v1 == 1 ~ "Step-parent",
                    a1_relation_v1 == 2 ~ "Grandparent",
                    a1_relation_v1 == 3 ~ "Foster parent",
                    a1_relation_v1 == 4 ~ "Other: Relative",
                    a1_relation_v1 == 5 ~ "Other: Non-relative",
                    TRUE ~ NA_character_),
      
                  a1_relation_v2 = case_when(
                    A1_RELATION == 1 ~ 0,
                    A1_RELATION == 3 ~ 1,
                    A1_RELATION %in% c(2,4,6,7) ~ 2,
                    TRUE ~ NA),
                  a1_relation_cat2 = case_when(
                    a1_relation_v2 == 0 ~ "Biological parent or adoptive parent",
                    a1_relation_v2 == 1 ~ "Grandparent",
                    a1_relation_v2 == 2 ~ "Other",
                    TRUE ~ NA_character_),
                  
                  #How are you related to this child?
                  a2_relation_v1 = case_when(
                    A2_RELATION == 1 ~ 0,
                    A2_RELATION == 2 ~ 1,
                    A2_RELATION == 3 ~ 2,
                    A2_RELATION == 4 ~ 3,
                    A2_RELATION == 6 ~ 4,
                    A2_RELATION == 7 ~ 5,
                    TRUE ~ NA),
                  a2_relation_cat = case_when(
                    a2_relation_v1 == 0 ~ "Biological parent or adoptive parent",
                    a2_relation_v1 == 1 ~ "Step-parent",
                    a2_relation_v1 == 2 ~ "Grandparent",
                    a2_relation_v1 == 3 ~ "Foster parent",
                    a2_relation_v1 == 4 ~ "Other: Relative",
                    a2_relation_v1 == 5 ~ "Other: Non-relative",
                    TRUE ~ NA_character_),
      
      
      
                #Including co‐pays and amounts reimbursed from Health Savings Accounts (HSA) and Flexible Spending  Accounts (FSA), how much money did you pay for this child's medical, health, dental, and vision care  DURING THE PAST 12 MONTHS?
                  how_much_v1 = case_when(
                    HOWMUCH == 1 ~ 0,
                    HOWMUCH == 2 ~ 1,
                    HOWMUCH == 3 ~ 2,
                    HOWMUCH == 4 ~ 3,
                    HOWMUCH == 5 ~ 4,
                    HOWMUCH == 6 ~ 5,
                    TRUE ~ NA),
                  how_much_cat = case_when(
                    how_much_v1 == 0 ~ "$0 (no medical or health-related expenses",
                    how_much_v1 == 1 ~ "$1-249",
                    how_much_v1 == 2 ~ "$250-499",
                    how_much_v1 == 3 ~ "$500-999",
                    how_much_v1 == 4 ~ "$1,000-5,000",
                    how_much_v1 == 5 ~ "More than $5,000",
                    TRUE ~ NA_character_),
      
                  #In general, how would you describe this child's health?
                  ch_health_v1 = case_when(
                    K2Q01 %in% c(4,5) ~ 1,
                    K2Q01 %in% c(1,2,3) ~ 0,
                    TRUE ~ NA),
                  ch_health_cat = case_when(
                    ch_health_v1 == 1 ~ "Poor/fair",
                    ch_health_v1 == 0 ~ "Excellent, very good, good",
                    TRUE ~ NA_character_),
      
                  #Does this child CURRENTLY need or use medicine prescribed by a doctor, other than vitamins? (C_K2Q10)
                  ch_medication_v1 = case_when(
                    SC_K2Q10 == 1 ~ 1,
                    SC_K2Q10 == 2 ~ 0,
                    TRUE ~ NA),
                  
                  ch_medication_cat = case_when(
                    ch_medication_v1 == 1 ~ "Yes",
                    ch_medication_v1 == 0 ~ "No",
                  TRUE ~ NA_character_),
    
                  #Does this child need or use more medical care, mental health, or educational services than is usual for  most children of the same age? (C_K2Q13)
                  ch_care_v1 = case_when (
                    SC_K2Q13 == 1 ~ 1,
                    SC_K2Q13 == 2 ~ 0,
                    TRUE ~ NA),
                  
                  ch_care_cat = case_when (
                    ch_care_v1 == 1 ~ "Yes",
                    ch_care_v1 == 0 ~ "No",
                    TRUE ~ NA_character_),
      
                CYSHCN_v1 = case_when(
                  SC_CSHCN == 2 ~ 0,
                  SC_CSHCN == 1 ~ 1,
                  TRUE ~ NA),
                CYSHCN_cat = case_when(
                  CYSHCN_v1 == 0 ~ "No",
                  CYSHCN_v1 == 1 ~ "Yes",
                  TRUE ~ NA_character_),
     
                             CYSHCN_EBDP_v1 = case_when(
                               SC_CSHCN == 2 ~ 0,
                               SC_CSHCN == 1 & SC_K2Q22 == 1 & SC_K2Q23 == 1 ~ 2,
                               SC_CSHCN == 1 ~ 1,
                               TRUE ~ NA),
                             CYSHCN_EBDP_cat = case_when(
                               CYSHCN_EBDP_v1 == 0 ~ "No SHCN",
                               CYSHCN_EBDP_v1 == 1 ~ "CYSHCN",
                               CYSHCN_EBDP_v1 == 2 ~ "CYSHCN + EBDP",
                               TRUE ~ NA_character_),
                              
                a1_age_v1 = case_when(
                  A1_AGE == 999 ~ NA,
                  A1_AGE %in% c(18:25) ~ 0,
                  A1_AGE %in% c(26:34) ~ 1,
                  A1_AGE %in% c(35:49) ~ 2,
                  A1_AGE %in% c(50:64) ~ 3,
                  A1_AGE > 64 ~ 4,
                  TRUE ~ NA),
      
                a1_age_cat = case_when(
                  a1_age_v1 == 0 ~ "18-25 years",
                  a1_age_v1 == 1 ~ "26-34 years",
                  a1_age_v1 == 2 ~ "35-49 years",
                  a1_age_v1 == 3 ~ "50-64 years",
                  a1_age_v1 == 4 ~ "65 years or older",
                  TRUE ~ NA_character_),
    
              
              #Overweight
              overweight_v1 = case_when(
                OVERWEIGHT == 1 ~ 1,
                OVERWEIGHT == 2 ~ 0, 
                TRUE ~ NA),
              
              overweight_cat = case_when(
                overweight_v1 == 0 ~ "No",
                overweight_v1 == 1 ~ "Yes",
                TRUE ~ NA_character_),

            #Weight Concern
              weight_concern_v1 = case_when(
                WGTCONC == 3 ~ 0,
                WGTCONC == 2 ~ 1, 
                WGTCONC == 1 ~ 2,
                TRUE ~ NA),
              
              weight_concern_cat = case_when(
                weight_concern_v1 == 0 ~ "No, not concerned",
                weight_concern_v1 == 1 ~ "Yes, it's too low",
                weight_concern_v1 == 2 ~ "Yes, it's too high",
                TRUE ~ NA_character_))

    #Convert _v1 variables to factor variables;
    data_nsch$avoidchg_v1 <- as_factor(data_nsch$avoidchg_v1)
    data_nsch$ins_type_v1 <- as_factor(data_nsch$ins_type_v1)
    data_nsch$race_all_v1 <- as_factor(data_nsch$race_all_v1)
    data_nsch$hisp_v1 <- as_factor(data_nsch$hisp_v1)
    data_nsch$sex_v1 <- as_factor(data_nsch$sex_v1) 
    data_nsch$famstruct_v1 <- as_factor(data_nsch$famstruct_v1)
    data_nsch$born_outUS_v1 <- as_factor(data_nsch$born_outUS_v1)
    data_nsch$nonexpan_state_v1 <- as_factor(data_nsch$nonexpan_state_v1)
    data_nsch$region_v1 <- as_factor(data_nsch$region_v1)
    data_nsch$rural_v1 <- as_factor(data_nsch$rural_v1)
    #data_nsch$income_v1 <- as_factor(data_nsch$income_v1)
    data_nsch$agecat_5_v1 <- as_factor(data_nsch$agecat_5_v1)
    data_nsch$a1_sex_v1 <- as_factor(data_nsch$a1_sex_v1)
    data_nsch$a1_age_v1 <- as_factor(data_nsch$a1_age_v1)
    data_nsch$a1_relation_v1 <- as_factor(data_nsch$a1_relation_v1)
    data_nsch$a1_relation_v2 <- as_factor(data_nsch$a1_relation_v2)
    data_nsch$adult_count_v1 <- as_factor(data_nsch$adult_count_v1)
    data_nsch$a1_born_v1 <- as_factor(data_nsch$a1_born_v1)
    data_nsch$a1_employed_v1 <- as_factor(data_nsch$a1_employed_v1)
    data_nsch$employed_house_v1 <- as_factor(data_nsch$employed_house_v1)
    data_nsch$a1_grade_v1 <- as_factor(data_nsch$a1_grade_v1)
    data_nsch$a1_grade_v2 <- as_factor(data_nsch$a1_grade_v2)
    data_nsch$grade_v1 <- as_factor(data_nsch$grade_v1)
    data_nsch$a1_marital_v1 <- as_factor(data_nsch$a1_marital_v1)
    data_nsch$a1_marital_v2 <- as_factor(data_nsch$a1_marital_v2)
    data_nsch$ch_medication_v1 <- as_factor(data_nsch$ch_medication_v1)
    data_nsch$ch_care_v1 <- as_factor(data_nsch$ch_care_v1)
    data_nsch$how_much_v1 <- as_factor(data_nsch$how_much_v1)
    data_nsch$CYSHCN_v1 <- as_factor(data_nsch$CYSHCN_v1)
    data_nsch$region_v1 <- as_factor(data_nsch$region_v1)
    data_nsch$overweight_v1 <- as_factor(data_nsch$overweight_v1)
    data_nsch$weight_concern_v1 <- as_factor (data_nsch$weight_concern_v1)
    data_nsch$year_new <- as_factor(data_nsch$year_new)
    data_nsch$CYSHCN_EBDP_v1 <- as_factor(data_nsch$CYSHCN_EBDP_v1)
    data_nsch$emp_ins_v1 <- as_factor(data_nsch$emp_ins_v1) 
    data_nsch$tot_kids_v1 <- as_factor(data_nsch$tot_kids_v1)
    
    #seeing if this will fix issue
    data_nsch$agecat_5_cat <- as_factor(data_nsch$agecat_5_cat)

table(data_nsch$region_cat, useNA = "ifany") 

table(data_nsch$year_new,
      data_nsch$tot_kids_cat,
      useNA = "ifany",
      dnn = c("Year", "Total Kids Category"))

library(gmodels)
CrossTable(data_nsch$FIPSST, data_nsch$region_cat, missing.include = FALSE)

#create data set with only created variables for Table 1 ####  
   
test_data <- as.data.frame(data_nsch [, c("HHID", "STRATUM", "FIPSST", "FWC_comb", "year_new", "a1_menthealth_fullcat", "a1_physhealth_fullcat",
                     "avoidchg_cat", "ins_type_cat", "emp_ins_cat", "race_all_cat", "hisp_cat", "sex_cat","rural_cat",
                     "famstruct_cat", "nonexpan_state_cat", "region_cat", "born_outUS_cat",  
                     "tot_kids_cat","agecat_5_cat","ch_health_cat","ch_medication_cat", 
                     "ch_care_cat", "CYSHCN_EBDP_cat", "a1_relation_cat2","a1_sex_cat", 
                     "a1_employed_cat", "a1_grade_cat2", "a1_marital_cat2", "a1_age_cat",
                     "a1_physhealth_cat", "a1_menthealth_cat", "employed_house_cat",
                      "grade_cat","how_much_cat", "a1_born_cat")])


    test_data$avoidchg_cat <- forcats::fct_na_value_to_level(test_data$avoidchg_cat)
#create data set with only created variables for logistic regression and save for SAS####           
log_ready<- data_nsch [, c("HHID", "STRATUM", "FIPSST", "FWC_comb", "year_new",
                     "avoidchg_v1", "ins_type_v1", "emp_ins_v1","race_all_v1", "hisp_v1", "sex_v1", "rural_v1",
                     "famstruct_v1", "nonexpan_state_v1", "region_v1", "born_outUS_v1", 
                     "tot_kids_v1", "agecat_5_v1","ch_medication_v1", 
                     "FPL_I1", "FPL_I2", "FPL_I3", "FPL_I4", "FPL_I5", "FPL_I6",
                     "ch_care_v1", "CYSHCN_v1", "CYSHCN_EBDP_v1", "a1_relation_v2","a1_sex_v1", "a1_born_v1", 
                     "a1_employed_v1", "a1_grade_v2", "a1_marital_v2", "a1_age_v1",
                     "a1_physhealth_v1", "a1_menthealth_v1", 
                      "grade_v1","how_much_v1")]
  
write.csv(log_ready, "/Users/tiffanylemon/Library/CloudStorage/OneDrive-ArizonaStateUniversity/ASU/Research/6. NSCH/Derived_datasets/data_nsch_SAS_1623_v1.csv", 
          na = ".")

#Label variables ==== 
        
        var_label(log_ready) <- list(
          avoidchg_v1 = "Avoided changing jobs to maintain child's insurance",
          ins_type_v1 = "Child health insurance type",
          emp_ins_v1 = "Child covered by insurance through a current or former employer or union",
          race_all_v1 = "Race",
          hisp_v1 = "Hispanic",
          sex_v1 = "Sex",
          rural_v1 = "Rural (Not Metropolitan Statistical Area)",
          famstruct_v1 = "Family structure",
          nonexpan_state_v1 = "Non-expansion state",
          born_outUS_v1= "Child born outside US",
          #income_v1 = "Poverty level",
          agecat_5_v1 = "Age (categories)",
          tot_kids_v1 = "Number of children in household",
          a1_sex_v1 = "Adult sex",
          a1_relation_v2 = "Adult relationship with child",
          a1_born_v1 = "Adult birthplace",
          a1_employed_v1 = "Adult employment status",
          a1_grade_v2 = "Adult educational attainment",
          a1_marital_v2 = "Adult marital status",
          ch_medication_v1 = "Child needs prescribed medication",
          ch_care_v1 = "Child needs more medical care than others same-age children", 
          how_much_v1 = "Child health care costs in past",
          a1_age_v1 = "Age (categories)",
          CYSHCN_v1 = "Child or youth with special health care needs",
          CYSHCN_EBDP_v1 = "Level of special health care needs",
          region_v1 = "U.S. Census region"
          
        )
        
        #Label variables within 
       
        var_label(test_data) <- list(
          avoidchg_cat = "Avoided changing jobs to maintain child's insurance",
          ins_type_cat = "Child health insurance type",
          emp_ins_cat = "Child covered by insurance through a current or former employer or union",
          race_all_cat = "Race",
          hisp_cat = "Hispanic",
          sex_cat = "Sex",
          famstruct_cat = "Family structure",
          nonexpan_state_cat = "Non-expansion state",
          rural_cat = "Rural (Not Metropolitan Statistical Area)",
          born_outUS_cat= "Child born outside US",
          #income_cat = "Poverty level",
          agecat_5_cat = "Age (categories)",
          tot_kids_cat = "Number of children in household",
          a1_sex_cat = "Adult sex",
          a1_relation_cat2 = "Adult relationship with child",
          a1_born_cat = "Adult birthplace",
          a1_employed_cat = "Adult employment status",
          a1_grade_cat2 = "Adult educational attainment",
          a1_marital_cat2 = "Adult marital status",
          a1_physhealth_fullcat = "Caregiver self-rated physical health",
          a1_menthealth_fullcat = "Caregiver self-rated mental health",
          ch_medication_cat = "Child needs prescribed medication",
          ch_care_cat = "Child needs more medical care than others same-age children", 
          how_much_cat = "Child health care costs in past",
          employed_house_cat = "Household employment status",
          a1_age_cat = "Age (categories)",
          #CYSHCN_cat = "Child with special health care needs",
          CYSHCN_EBDP_cat = "Level of special health care needs",
          region_cat = "U.S. Census region"
          
        )
        
        
#Table 1 ==== 

#full survey design       
nsch_svy <- survey::svydesign(ids = ~HHID, strata = ~FIPSST+STRATUM, weights = ~FWC_comb,
                      nest = TRUE, data=data_nsch)
        
        
#sub sample of youth with private coverage
nsch_private <- subset(nsch_svy, ins_type_v1 %in% c(2,3) & emp_ins_v1 ==1)



        #Overall average
        svyciprop(~I(avoidchg_v1==1), nsch_private, method="likelihood")
        

        
        
#Table with unweighted data 
joblock_table1_unweighted_B <- tbl_svysummary(nsch_private,
                                 by = avoidchg_cat,
                                 statistic = list(all_categorical() ~ "{n_unweighted} ({p_unweighted})"),
                                 digits = everything() ~ 0,
                                 type = everything() ~ "categorical",
                                 missing = "ifany",
                                 sort = all_categorical(TRUE) ~ "frequency",
                                 percent = "column",
                                 include = c(agecat_5_cat, race_all_cat, hisp_cat, sex_cat,
                                             born_outUS_cat, ins_type_cat, emp_ins_cat, CYSHCN_EBDP_cat, how_much_cat, tot_kids_cat,
                                             region_cat, famstruct_cat, grade_cat, employed_house_cat,
                                             a1_relation_cat2, a1_sex_cat, a1_age_cat,
                                             a1_employed_cat, a1_grade_cat2, a1_marital_cat2,
                                             a1_physhealth_cat, a1_menthealth_cat),
                                 label = list(agecat_5_cat = "Age, categories", race_all_cat = "Race", hisp_cat = "Hispanic ethnicity", sex_cat = "Sex",
                                              born_outUS_cat = "Child born outside US", region_cat = "Region", famstruct_cat = "Family structure", grade_cat = "Highest household educational attainment", income_cat = "Household poverty level (%FPL)", employed_house_cat = "Household employment",
                                              ins_type_cat = "Child insurance coverage", emp_ins_cat = "Child covered by employer or union insurance", CYSHCN_EBDP_cat = "Child special healthcare needs", how_much_cat = "Cost of child healthcare in past year", tot_kids_cat = "Number of children in household",
                                              a1_relation_cat2 = "Adult relationship to child", a1_sex_cat = "Adult sex", a1_age_cat = "Adult age",
                                              a1_employed_cat = "Adult employment status", a1_grade_cat2 = "Adult educational attainment", a1_marital_cat2 = "Adult marital status",
                                              a1_physhealth_cat = "Adult physical health", a1_menthealth_cat = "Adult mental health")) %>% 
                                            add_n(statistic="{p_miss}") %>%
                                            add_overall() %>%
                                            add_p(pvalue_fun = ~style_pvalue(.x, digits =2)) %>%
                                            add_q() %>%
                                            modify_header(label="Job Lock") %>%
                                            bold_labels()%>%
                                            modify_spanning_header(c("stat_1", "stat_2") ~ "**Job Lock**")
                                          
                                          
joblock_table1_unweighted_B %>%
  as_gt() %>%
  gt::gtsave(filename = "Tables/Table1_Private_Employ_unweighted_v1.docx") # use extensions .png, .html, .docx, .rtf, .tex, .ltx                                         
                                          


#Table with weighted data


joblock_table1_weighted_B <- tbl_svysummary(nsch_private,
                                            by = avoidchg_cat,
                                            statistic = list(all_categorical() ~ "{n} ({p})"),
                                            digits = list(all_categorical() ~ c(0, 1)),  # n with 0 decimals, p with 2 decimals
                                            type = everything() ~ "categorical",
                                            missing = "ifany",
                                            sort = all_categorical(TRUE) ~ "frequency",
                                            percent = "column",
                                            include = c(agecat_5_cat, race_all_cat, hisp_cat, sex_cat,
                                                        born_outUS_cat, ins_type_cat, emp_ins_cat, CYSHCN_EBDP_cat, how_much_cat, tot_kids_cat,
                                                        region_cat, famstruct_cat, grade_cat, employed_house_cat,
                                                        a1_relation_cat2, a1_sex_cat, a1_age_cat,
                                                        a1_employed_cat, a1_grade_cat2, a1_marital_cat2,
                                                        a1_physhealth_cat, a1_menthealth_cat),
                                            label = list(agecat_5_cat = "Age, categories", race_all_cat = "Race", hisp_cat = "Hispanic ethnicity", sex_cat = "Sex",
                                                         born_outUS_cat = "Child born outside US", region_cat = "Region", famstruct_cat = "Family structure", grade_cat = "Highest household educational attainment", income_cat = "Household poverty level (%FPL)", employed_house_cat = "Household employment",
                                                         ins_type_cat = "Child insurance coverage", emp_ins_cat = "Child covered by employer or union insurance", CYSHCN_EBDP_cat = "Child special healthcare needs", how_much_cat = "Cost of child healthcare in past year", tot_kids_cat = "Number of children in household",
                                                         a1_relation_cat2 = "Adult relationship to child", a1_sex_cat = "Adult sex", a1_age_cat = "Adult age",
                                                         a1_employed_cat = "Adult employment status", a1_grade_cat2 = "Adult educational attainment", a1_marital_cat2 = "Adult marital status",
                                                         a1_physhealth_cat = "Adult physical health", a1_menthealth_cat = "Adult mental health")) %>% 
                                                          add_overall() 
 
  
  
  add_n(statistic="{p_miss}") %>%
  add_overall() %>%
  add_p(pvalue_fun = ~style_pvalue(.x, digits =2)) %>%
  add_q() %>%
  modify_header(label="Job Lock") %>%
  bold_labels()%>%
  modify_spanning_header(c("stat_1", "stat_2") ~ "**Job Lock**")

  
  


joblock_table1_weighted_B %>%
  as_gt() %>%
  gt::gtsave(filename = "Tables/Table1_Private_Employ_weighted_v1.docx") # use extensions .png, .html, .docx, .rtf, .tex, .ltx                                         



joblock_table1_weighted_B_HealthAffairs_RR <- tbl_svysummary(nsch_private,
                                            by = avoidchg_cat,
                                            statistic = list(all_categorical() ~ "{p}"),
                                            digits = list(all_categorical() ~ c(1, 1)),  # n with 0 decimals, p with 2 decimals
                                            type = everything() ~ "categorical",
                                            missing = "ifany",
                                            sort = all_categorical(TRUE) ~ "frequency",
                                            percent = "column",
                                            include = c(agecat_5_cat, race_all_cat, hisp_cat, sex_cat,
                                                        born_outUS_cat, ins_type_cat, emp_ins_cat, CYSHCN_EBDP_cat, how_much_cat, tot_kids_cat,
                                                        region_cat, famstruct_cat, grade_cat, employed_house_cat,
                                                        a1_relation_cat2, a1_sex_cat, a1_age_cat,
                                                        a1_employed_cat, a1_grade_cat2, a1_marital_cat2,
                                                        a1_physhealth_cat, a1_menthealth_cat),
                                            label = list(agecat_5_cat = "Age, categories", race_all_cat = "Race", hisp_cat = "Hispanic ethnicity", sex_cat = "Sex",
                                                         born_outUS_cat = "Child born outside US", region_cat = "Region", famstruct_cat = "Family structure", grade_cat = "Highest household educational attainment", income_cat = "Household poverty level (%FPL)", employed_house_cat = "Household employment",
                                                         ins_type_cat = "Child insurance coverage", emp_ins_cat = "Child covered by employer or union insurance", CYSHCN_EBDP_cat = "Child special healthcare needs", how_much_cat = "Cost of child healthcare in past year", tot_kids_cat = "Number of children in household",
                                                         a1_relation_cat2 = "Adult relationship to child", a1_sex_cat = "Adult sex", a1_age_cat = "Adult age",
                                                         a1_employed_cat = "Adult employment status", a1_grade_cat2 = "Adult educational attainment", a1_marital_cat2 = "Adult marital status",
                                                         a1_physhealth_cat = "Adult physical health", a1_menthealth_cat = "Adult mental health")) %>%
                                                          add_overall() 

joblock_table1_weighted_B_HealthAffairs_RR %>%
  as_gt() %>%
  gt::gtsave(filename = "Tables/Table1_Private_Employ_weighted_HealthAffairs_RR.docx") # use extensions .png, .html, .docx, .rtf, .tex, .ltx                                         

#Table statistics for table ####



# Your list of variables
cat_vars <- c(
  "agecat_5_cat", "race_all_cat", "hisp_cat", "sex_cat",
  "born_outUS_cat", "ins_type_cat", "CYSHCN_EBDP_cat", "how_much_cat", "tot_kids_cat",
  "region_cat", "famstruct_cat", "grade_cat", "employed_house_cat",
  "a1_relation_cat2", "a1_sex_cat", "a1_age_cat",
  "a1_employed_cat", "a1_grade_cat2", "a1_marital_cat2",
  "a1_physhealth_cat", "a1_menthealth_cat"
)

group_var <- "avoidchg_cat"

# Function to print cross-tab + p-value for each variable
svy_cat_summary <- function(var, group, design) {
  # Coerce to factor
  design$variables[[var]] <- as.factor(design$variables[[var]])
  design$variables[[group]] <- as.factor(design$variables[[group]])
  
  # Create table and proportions
  tab <- tryCatch({
    svytable(as.formula(paste("~", var, "+", group)), design = design)
  }, error = function(e) return(NULL))
  
  if (is.null(tab)) {
    cat("\n==============================\n")
    cat("Variable:", var, "| Group:", group, "\n")
    cat("Tabulation failed.\n")
    return(NULL)
  }
  
  prop_tab <- prop.table(tab, margin = 2) * 100
  
  # Run chi-square test
  chi <- tryCatch({
    svychisq(as.formula(paste("~", var, "+", group)), design = design)
  }, error = function(e) return(NULL))
  
  # Output results
  cat("\n==============================\n")
  cat("Variable:", var, "| Group:", group, "\n\n")
  print(round(prop_tab, 1))
  
  if (!is.null(chi)) {
    cat("\nChi-square p-value:", format.pval(chi$p.value, digits = 4, eps = .Machine$double.eps), "\n")
  } else {
    cat("\nChi-square test could not be computed.\n")
  }
}

# Loop over all variables and display results
for (v in cat_vars) {
  svy_cat_summary(v, group_var, design = nsch_private)
}


#95% CI for Table 1 ####

# Calculate survey-weighted proportions and 95% CI of job lock within each CSHCN group
results <- svyby(
  ~agecat_5_cat,
  ~avoidchg_cat,  # Replace with your stratifying variable
  design = nsch_private,
  svymean,
  vartype = c("ci"),
  level = 0.95,
  na.rm = TRUE
)


# — or using readr for a cleaner write —
# install.packages("readr")   # if not yet installed

write_csv(
  as.data.frame(results),
  "Tables/95CI/svyby_agecat_by_avoidchg.csv"
)

#RACE
# Calculate survey-weighted proportions and 95% CI of job lock within each CSHCN group
results <- svyby(
  ~race_all_cat,
  ~avoidchg_cat,  # Replace with your stratifying variable
  design = nsch_private,
  svymean,
  vartype = c("ci"),
  level = 0.95,
  na.rm = TRUE
)


# — or using readr for a cleaner write —
# install.packages("readr")   # if not yet installed

write_csv(
  as.data.frame(results),
  "Tables/95CI/svyby_RACEcat_by_avoidchg.csv"
)

#ETHNICITY
# Calculate survey-weighted proportions and 95% CI of job lock within each CSHCN group
results <- svyby(
  ~hisp_cat,
  ~avoidchg_cat,  # Replace with your stratifying variable
  design = nsch_private,
  svymean,
  vartype = c("ci"),
  level = 0.95,
  na.rm = TRUE
)


# — or using readr for a cleaner write —
# install.packages("readr")   # if not yet installed

write_csv(
  as.data.frame(results),
  "Tables/95CI/svyby_HISPcat_by_avoidchg.csv"
)

#SEX
# Calculate survey-weighted proportions and 95% CI of job lock within each CSHCN group
results <- svyby(
  ~sex_cat,
  ~avoidchg_cat,  # Replace with your stratifying variable
  design = nsch_private,
  svymean,
  vartype = c("ci"),
  level = 0.95,
  na.rm = TRUE
)


# — or using readr for a cleaner write —
# install.packages("readr")   # if not yet installed

write_csv(
  as.data.frame(results),
  "Tables/95CI/svyby_SEXcat_by_avoidchg.csv"
)

#BORN US
# Calculate survey-weighted proportions and 95% CI of job lock within each CSHCN group
results <- svyby(
  ~born_outUS_cat,
  ~avoidchg_cat,  # Replace with your stratifying variable
  design = nsch_private,
  svymean,
  vartype = c("ci"),
  level = 0.95,
  na.rm = TRUE
)


# — or using readr for a cleaner write —
# install.packages("readr")   # if not yet installed

write_csv(
  as.data.frame(results),
  "Tables/95CI/svyby_BORNUScat_by_avoidchg.csv"
)

#INSURANCE
# Calculate survey-weighted proportions and 95% CI of job lock within each CSHCN group
results <- svyby(
  ~ins_type_cat,
  ~avoidchg_cat,  # Replace with your stratifying variable
  design = nsch_private,
  svymean,
  vartype = c("ci"),
  level = 0.95,
  na.rm = TRUE
)


# — or using readr for a cleaner write —
# install.packages("readr")   # if not yet installed

write_csv(
  as.data.frame(results),
  "Tables/95CI/svyby_INSTYPEcat_by_avoidchg.csv"
)

#CSHCN
# Calculate survey-weighted proportions and 95% CI of job lock within each CSHCN group
results <- svyby(
  ~CYSHCN_EBDP_cat,
  ~avoidchg_cat,  # Replace with your stratifying variable
  design = nsch_private,
  svymean,
  vartype = c("ci"),
  level = 0.95,
  na.rm = TRUE
)


# — or using readr for a cleaner write —
# install.packages("readr")   # if not yet installed

write_csv(
  as.data.frame(results),
  "Tables/95CI/svyby_CSHCNcat_by_avoidchg.csv"
)

#HOWMUCH
# Calculate survey-weighted proportions and 95% CI of job lock within each CSHCN group
results <- svyby(
  ~how_much_cat,
  ~avoidchg_cat,  # Replace with your stratifying variable
  design = nsch_private,
  svymean,
  vartype = c("ci"),
  level = 0.95,
  na.rm = TRUE
)


# — or using readr for a cleaner write —
# install.packages("readr")   # if not yet installed

write_csv(
  as.data.frame(results),
  "Tables/95CI/svyby_HOWMUCHcat_by_avoidchg.csv"
)


#TOTKIDS
# Calculate survey-weighted proportions and 95% CI of job lock within each CSHCN group
results <- svyby(
  ~tot_kids_cat,
  ~avoidchg_cat,  # Replace with your stratifying variable
  design = nsch_private,
  svymean,
  vartype = c("ci"),
  level = 0.95,
  na.rm = TRUE
)


# — or using readr for a cleaner write —
# install.packages("readr")   # if not yet installed

write_csv(
  as.data.frame(results),
  "Tables/95CI/svyby_TOTKIDScat_by_avoidchg.csv"
)

#REGION
# Calculate survey-weighted proportions and 95% CI of job lock within each CSHCN group
results <- svyby(
  ~region_cat,
  ~avoidchg_cat,  # Replace with your stratifying variable
  design = nsch_private,
  svymean,
  vartype = c("ci"),
  level = 0.95,
  na.rm = TRUE
)


# — or using readr for a cleaner write —
# install.packages("readr")   # if not yet installed

write_csv(
  as.data.frame(results),
  "Tables/95CI/svyby_REGIONcat_by_avoidchg.csv"
)

#FAMILY
# Calculate survey-weighted proportions and 95% CI of job lock within each CSHCN group
results <- svyby(
  ~famstruct_cat,
  ~avoidchg_cat,  # Replace with your stratifying variable
  design = nsch_private,
  svymean,
  vartype = c("ci"),
  level = 0.95,
  na.rm = TRUE
)


# — or using readr for a cleaner write —
# install.packages("readr")   # if not yet installed

write_csv(
  as.data.frame(results),
  "Tables/95CI/svyby_FAMILYcat_by_avoidchg.csv"
)

#RELATION
# Calculate survey-weighted proportions and 95% CI of job lock within each CSHCN group
results <- svyby(
  ~a1_relation_cat2,
  ~avoidchg_cat,  # Replace with your stratifying variable
  design = nsch_private,
  svymean,
  vartype = c("ci"),
  level = 0.95,
  na.rm = TRUE
)


# — or using readr for a cleaner write —
# install.packages("readr")   # if not yet installed

write_csv(
  as.data.frame(results),
  "Tables/95CI/svyby_RELATIONcat_by_avoidchg.csv"
)


#ADULT SEX
# Calculate survey-weighted proportions and 95% CI of job lock within each CSHCN group
results <- svyby(
  ~a1_sex_cat,
  ~avoidchg_cat,  # Replace with your stratifying variable
  design = nsch_private,
  svymean,
  vartype = c("ci"),
  level = 0.95,
  na.rm = TRUE
)


# — or using readr for a cleaner write —
# install.packages("readr")   # if not yet installed

write_csv(
  as.data.frame(results),
  "Tables/95CI/svyby_A1SEXcat_by_avoidchg.csv"
)


#ADULT AGE
# Calculate survey-weighted proportions and 95% CI of job lock within each CSHCN group
results <- svyby(
  ~a1_age_cat,
  ~avoidchg_cat,  # Replace with your stratifying variable
  design = nsch_private,
  svymean,
  vartype = c("ci"),
  level = 0.95,
  na.rm = TRUE
)


# — or using readr for a cleaner write —
# install.packages("readr")   # if not yet installed

write_csv(
  as.data.frame(results),
  "Tables/95CI/svyby_A1AGEcat_by_avoidchg.csv"
)

#ADULT GRADE
# Calculate survey-weighted proportions and 95% CI of job lock within each CSHCN group
results <- svyby(
  ~a1_grade_cat2,
  ~avoidchg_cat,  # Replace with your stratifying variable
  design = nsch_private,
  svymean,
  vartype = c("ci"),
  level = 0.95,
  na.rm = TRUE
)


# — or using readr for a cleaner write —
# install.packages("readr")   # if not yet installed

write_csv(
  as.data.frame(results),
  "Tables/95CI/svyby_A1GRADEcat_by_avoidchg.csv"
)

#ADULT MARITAL
# Calculate survey-weighted proportions and 95% CI of job lock within each CSHCN group
results <- svyby(
  ~a1_marital_cat2,
  ~avoidchg_cat,  # Replace with your stratifying variable
  design = nsch_private,
  svymean,
  vartype = c("ci"),
  level = 0.95,
  na.rm = TRUE
)


# — or using readr for a cleaner write —
# install.packages("readr")   # if not yet installed

write_csv(
  as.data.frame(results),
  "Tables/95CI/svyby_A1MARITALcat_by_avoidchg.csv"
)

#ADULT PHYSICAL HEALTH
# Calculate survey-weighted proportions and 95% CI of job lock within each CSHCN group
results <- svyby(
  ~a1_physhealth_cat,
  ~avoidchg_cat,  # Replace with your stratifying variable
  design = nsch_private,
  svymean,
  vartype = c("ci"),
  level = 0.95,
  na.rm = TRUE
)


# — or using readr for a cleaner write —
# install.packages("readr")   # if not yet installed

write_csv(
  as.data.frame(results),
  "Tables/95CI/svyby_A1PHYScat_by_avoidchg.csv"
)


#ADULT MENTAL HEALTH
# Calculate survey-weighted proportions and 95% CI of job lock within each CSHCN group
results <- svyby(
  ~a1_menthealth_cat,
  ~avoidchg_cat,  # Replace with your stratifying variable
  design = nsch_private,
  svymean,
  vartype = c("ci"),
  level = 0.95,
  na.rm = TRUE
)


# — or using readr for a cleaner write —
# install.packages("readr")   # if not yet installed

write_csv(
  as.data.frame(results),
  "Tables/95CI/svyby_A1MENTALcat_by_avoidchg.csv"
)

# Print Table 1 p-values and percentages ####
library(dplyr)

# Empty list to collect results
all_results <- list()

# Loop over each variable
for (var in cat_vars) {
  try({
    # Force factors
    nsch_private$variables[[var]] <- as.factor(nsch_private$variables[[var]])
    nsch_private$variables[[group_var]] <- as.factor(nsch_private$variables[[group_var]])
    
    # svytable for proportions
    tab <- svytable(as.formula(paste("~", var, "+", group_var)), design = nsch_private)
    prop_tab <- round(100 * prop.table(tab, margin = 2), 1)
    
    # Chi-square
    chi <- svychisq(as.formula(paste("~", var, "+", group_var)), design = nsch_private)
    pval <- format.pval(chi$p.value, digits = 4, eps = .Machine$double.eps)
    
    # Store as data frame
    df <- as.data.frame.matrix(prop_tab)
    df$Variable <- var
    df$Category <- rownames(df)
    df$p_value <- pval
    
    all_results[[var]] <- df
  })
}

# Combine all
final_df <- bind_rows(all_results)

# Save to CSV
write.csv(final_df, "survey_bivariate_results.csv", row.names = FALSE)


#Revised Table 1 for Health Affairs R&R ####

TABLE1_RR <- tbl_svysummary(
  nsch_private,
  by        = avoidchg_cat,
  # include lower and upper 95% CI around the percent
  statistic = all_categorical() ~ "{n} ({p}% [{conf.low}%, {conf.high}%])",
  conf.level = 0.95,
  # specify digits: n = 0 dp, p = 1 dp, conf.low = 1 dp, conf.high = 1 dp
  digits    = all_categorical() ~ c(0, 1, 1, 1),
  type      = everything() ~ "categorical",
  missing   = "ifany",
  sort      = all_categorical(TRUE) ~ "frequency",
  percent   = "column",
  include   = c(
    agecat_5_cat, race_all_cat, hisp_cat, sex_cat,
    born_outUS_cat, ins_type_cat, emp_ins_cat, CYSHCN_EBDP_cat,
    how_much_cat, tot_kids_cat,
    region_cat, famstruct_cat, grade_cat, employed_house_cat,
    a1_relation_cat2, a1_sex_cat, a1_age_cat,
    a1_employed_cat, a1_grade_cat2, a1_marital_cat2,
    a1_physhealth_cat, a1_menthealth_cat
  ),
  label = list(
    agecat_5_cat     = "Age, categories",
    race_all_cat     = "Race",
    hisp_cat         = "Hispanic ethnicity",
    sex_cat          = "Sex",
    born_outUS_cat   = "Child born outside US",
    ins_type_cat     = "Child insurance coverage",
    emp_ins_cat      = "Child covered by employer/union insurance",
    CYSHCN_EBDP_cat  = "Child special healthcare needs",
    how_much_cat     = "Cost of child healthcare in past year",
    tot_kids_cat     = "Number of children in household",
    region_cat       = "Region",
    famstruct_cat    = "Family structure",
    grade_cat        = "Highest household educational attainment",
    employed_house_cat = "Household employment",
    a1_relation_cat2   = "Adult relationship to child",
    a1_sex_cat         = "Adult sex",
    a1_age_cat         = "Adult age",
    a1_employed_cat    = "Adult employment status",
    a1_grade_cat2      = "Adult educational attainment",
    a1_marital_cat2    = "Adult marital status",
    a1_physhealth_cat  = "Adult physical health",
    a1_menthealth_cat  = "Adult mental health"
  )
)
        

#Time trends (based on online tutorial) ####
table(data_nsch$avoidchg_cat, useNA = "ifany")


          #color palettes
            # The palette with black:
            cbp2 <- c("#E69F00", "#56B4E9", "#009E73",
                      "#F0E442", "#0072B2", "#CC79A7")

          # Survey design
        
            log_ready$year_new <- ordered(log_ready$year_new)
            nsch_svy <- svydesign(ids = ~ HHID, strata = ~ FIPSST + STRATUM, weights = ~ FWC_comb, variables = ~ a1_menthealth_v1 + 
                        avoidchg_v1 + ins_type_v1 + emp_ins_v1 + race_all_v1 + hisp_v1 + sex_v1 + famstruct_v1 + region_v1 + 
                        born_outUS_v1 + agecat_5_v1 + a1_sex_v1 + a1_relation_v2 + a1_born_v1 + a1_age_v1 +
                        a1_employed_v1 + a1_grade_v2 + a1_marital_v2 + how_much_v1 + CYSHCN_v1 + CYSHCN_EBDP_v1 +year_new,
                      nest = TRUE, data=log_ready)
            
            #sub sample of youth with private coverage
            nsch_private <- subset(nsch_svy, ins_type_v1 %in% c(2,3) & emp_ins_v1 ==1)
            nsch_private_noCSHCN <- subset(nsch_svy, ins_type_v1 %in% c(2,3) & emp_ins_v1 ==1 & CYSHCN_EBDP_v1 == 0)
            nsch_private_noEBDP <- subset(nsch_svy, ins_type_v1 %in% c(2,3) & emp_ins_v1 ==1 & CYSHCN_EBDP_v1 == 1)
            nsch_private_EBDP <- subset(nsch_svy, ins_type_v1 %in% c(2,3) & emp_ins_v1 ==1 & CYSHCN_EBDP_v1 == 2)
            
         
            options(digits=10)
            per_prev_all <- svyciprop(~I(avoidchg_v1==1), nsch_private, method="lo", df=degf(nsch_private))
            per_prev_noCSHCN <- svyciprop(~I(avoidchg_v1==1), nsch_private_noCSHCN, method="lo", df=degf(nsch_private_noCSHCN))
            per_prev_noEBDP <- svyciprop(~I(avoidchg_v1==1), nsch_private_noEBDP, method="lo", df=degf(nsch_private_noEBDP))
            per_prev_EBDP <- svyciprop(~I(avoidchg_v1==1), nsch_private_EBDP, method="lo", df=degf(nsch_private_EBDP))
            
            
            print(per_prev_all)
            print(per_prev_noCSHCN)
            print(per_prev_noEBDP)
            print(per_prev_EBDP)
            
            table(log_ready$year_new)
            
          #Overall trend
            survey_trend.overall_v1 <- svyglm(avoidchg_v1 ~ factor(year_new), family = quasibinomial(), nsch_private)
            
            round(
              cbind(
                summary(survey_trend.overall_v1, df.resid = degf(survey_trend.overall_v1$survey.design))$coef, 
                confint(survey_trend.overall_v1, df       = degf(survey_trend.overall_v1$survey.design))
              ), 4)
            
            
            
            # Plot the predicted values 
            fit.trend.overall_v1 <- ggpredict(survey_trend.overall_v1, terms = "year_new", design = nsch_private, ci_level = 0.95, digits=4 ) 
            
            summary(fit.trend.overall_v1)
            
            # The errorbars overlapped, so use position_dodge to move them horizontally
            pd <- position_dodge(0.1) # move them .05 to the left and right
            
            #Black-white line plot
            ggplot(fit.trend.overall_v1, aes(x, y=predicted, group=group, linetype=group)) + 
              geom_ribbon(aes(ymin=conf.low,ymax=conf.high),alpha=0.25)+
              geom_line(position=pd) +
              geom_point(position=pd, size=2, shape=21, fill="white") + # 21 is filled circle
              #geom_label(aes (label = format(round(predicted*100, 1))),
                       #  vjust = "outward", hjust = "outward",
                        # show.legend = FALSE) +
              xlab("Year") +
              ylab("Prevalence of Job Lock") +
             # scale_linetype_discrete(labels=c("No SHCN", "CSHCN w/o EBDP", "CSHCN w/ EBDP")) +                    # Use darker colors, lightness=40
              ggtitle("Prevalence of Job Lock in US Households with Children, 2016-2023") +
              expand_limits(y=0) +                        # Expand y range
              scale_y_continuous(labels = scales::percent) +   
              scale_x_continuous(breaks=c(0, 1, 2, 3, 4, 5, 6, 7), labels=c("2016", "2017","2018", "2019","2020", "2021", "2022", "2023"))+
              #scale_colour_manual(values=cbp2)+
              theme_classic() +
              theme(legend.position="top", legend.title = element_blank())               # Position legend in top left
            
            ggsave("Figures/time_overall_private_emp_vBW.png", width = 20, height = 20, units = "cm")
            
            
          # Survey-weight GLM model with interaction term
            
            survey_trend.CYSHCN_EBDP_v1 <- svyglm(avoidchg_v1 ~ factor(year_new) + factor(CYSHCN_EBDP_v1) + factor(year_new):factor(CYSHCN_EBDP_v1), family = quasibinomial(), nsch_private)
         
          round(
            cbind(
              summary(survey_trend.CYSHCN_EBDP_v1, df.resid = degf(survey_trend.CYSHCN_EBDP_v1$survey.design))$coef, 
              confint(survey_trend.CYSHCN_EBDP_v1, df       = degf(survey_trend.CYSHCN_EBDP_v1$survey.design))
            ), 4)
          
          
          
          summary(survey_trend.CYSHCN_EBDP_v1)
          
          # Plot the predicted values by CYSHCN_EBDP_v1
          fit.trend.CYSHCN_EBDP_v1 <- ggpredict(survey_trend.CYSHCN_EBDP_v1, terms = c("year_new", "CYSHCN_EBDP_v1"), design = nsch_private, ci_level = 0.95, digits=4 ) 
          
          summary(fit.trend.CYSHCN_EBDP_v1)
          
          # The errorbars overlapped, so use position_dodge to move them horizontally
          pd <- position_dodge(0.1) # move them .05 to the left and right
          
          
          #Color plot
          ggplot(fit.trend.CYSHCN_EBDP_v1, aes(x, y=predicted, color=group, group=group)) + 
            #geom_ribbon(aes(ymin=conf.low,ymax=conf.high),alpha=0.25)+
            geom_line(position=pd) +
            #geom_point(position=pd, size=2, shape=21, fill="white", aes(color=group)) + # 21 is filled circle
           #geom_label(aes (label = format(round(predicted*100, 1))),
                    # vjust = "outward", hjust = "outward",
                    # show.legend = FALSE) +
            xlab("Year") +
            ylab("Prevalence of Job Lock") +
            scale_color_hue(name="Children with special health care needs",    # Legend label, use darker colors
                            labels=c("No SHCN", "CSHCN w/o EBDP", "CSHCN w/ EBDP"),
                           l=40) +                    # Use darker colors, lightness=40
            ggtitle("Prevalence of Job Lock in US Households with Children by Special Health Care Needs, 2016-2023") +
            expand_limits(y=0) +                        # Expand y range
            scale_y_continuous(labels = scales::percent) +   
            scale_x_continuous(breaks=c(0, 1, 2, 3, 4, 5, 6, 7), labels=c("2016", "2017","2018", "2019","2020", "2021", "2022", "2023"))+
            #scale_colour_manual(values=cbp2)+
            theme_classic() +
            theme(legend.position="top", legend.title = element_blank())               # Position legend in top left
          
          ggsave("Figures/time_CYSHCN_EBDP_private_emp_v1.png", width = 35, height = 20, units = "cm")
          
          
          #Black-white line plot******CURRENT
          ggplot(fit.trend.CYSHCN_EBDP_v1, aes(x, y=predicted, group=group, linetype=group)) + 
            #geom_ribbon(aes(ymin=conf.low,ymax=conf.high),alpha=0.25)+
            geom_line(position=pd) +
           # geom_point(position=pd, size=2, shape=21, fill="white") + # 21 is filled circle
            #geom_label(aes (label = format(round(predicted*100, 1))),
                       #vjust = "outward", hjust = "outward",
                       #show.legend = FALSE) +
            xlab("Year") +
            ylab("Prevalence of DJ") +
            scale_linetype_discrete(labels=c("No SHCN", "CSHCN w/o EBDP", "CSHCN w/ EBDP")) +                    # Use darker colors, lightness=40
            #ggtitle("Prevalence of Job Lock in US Households with Children by Special Health Care Needs, 2016-2023") +
            expand_limits(y=0) +                        # Expand y range
            scale_y_continuous(labels = scales::percent) +   
            scale_x_continuous(breaks=c(0, 1, 2, 3, 4, 5, 6, 7), labels=c("2016", "2017","2018", "2019","2020", "2021", "2022", "2023"))+
            #scale_colour_manual(values=cbp2)+
            theme_classic() +
            theme(legend.position="top", legend.title = element_blank())               # Position legend in top left
          
          ggsave("Figures/time_CYSHCN_EBDP_private_emp_vBW_DJ.png", width = 20, height = 20, units = "cm")
          
          
  #Without error bars  
                          
          #Color plot
          ggplot(fit.trend.CYSHCN_EBDP_v1, aes(x, y=predicted, color=group, group=group)) + 
            #geom_ribbon(aes(ymin=conf.low,ymax=conf.high),alpha=0.25)+
            geom_line(position=pd) +
            geom_point(position=pd, size=2, shape=21, fill="white", aes(color=group)) + # 21 is filled circle
            geom_label(aes (label = format(round(predicted*100, 1))),
                       vjust = "outward", hjust = "outward",
                       show.legend = FALSE) +
            xlab("Year") +
            ylab("Prevalence of Job Lock") +
            scale_color_hue(name="Children with special health care needs",    # Legend label, use darker colors
                            labels=c("No SHCN", "CSHCN w/o EBDP", "CSHCN w/ EBDP"),
                            l=40) +                    # Use darker colors, lightness=40
            ggtitle("Prevalence of Job Lock in US Households with Children by Special Health Care Needs, 2016-2023") +
            expand_limits(y=0) +                        # Expand y range
            scale_y_continuous(labels = scales::percent) +   
            scale_x_continuous(breaks=c(0, 1, 2, 3, 4, 5, 6, 7), labels=c("2016", "2017","2018", "2019","2020", "2021", "2022", "2023"))+
            #scale_colour_manual(values=cbp2)+
            theme_classic() +
            theme(legend.position="top", legend.title = element_blank())               # Position legend in top left
          
          ggsave("Figures/time_CYSHCN_EBDP_private_emp_nobars_v1.png", width = 35, height = 20, units = "cm")
          
          
          #Black-white line plot
          ggplot(fit.trend.CYSHCN_EBDP_v1, aes(x, y=predicted, group=group, linetype=group)) + 
            #geom_ribbon(aes(ymin=conf.low,ymax=conf.high),alpha=0.25)+
            geom_line(position=pd) +
            geom_point(position=pd, size=2, shape=21, fill="white") + # 21 is filled circle
            geom_label(aes (label = format(round(predicted*100, 1))),
                       vjust = "outward", hjust = "outward",
                       show.legend = FALSE) +
            xlab("Year") +
            ylab("Prevalence of Job Lock") +
            scale_linetype_discrete(labels=c("No SHCN", "CSHCN w/o EBDP", "CSHCN w/ EBDP")) +                    # Use darker colors, lightness=40
            ggtitle("Prevalence of Job Lock in US Households with Children by Special Health Care Needs, 2016-2023") +
            expand_limits(y=0) +                        # Expand y range
            scale_y_continuous(labels = scales::percent) +   
            scale_x_continuous(breaks=c(0, 1, 2, 3, 4, 5, 6, 7), labels=c("2016", "2017","2018", "2019","2020", "2021", "2022", "2023"))+
            #scale_colour_manual(values=cbp2)+
            theme_classic() +
            theme(legend.position="top", legend.title = element_blank())               # Position legend in top left
          
          ggsave("Figures/time_CYSHCN_EBDP_private_nobars_vBW.png", width = 20, height = 20, units = "cm")
          


          
#Updated figure for Health Affairs R&R
          # 1. Tag your overall fit with a new group label & change existing lables to reorder the categories in the combined table
          fit.trend.overall_v2 <- fit.trend.overall_v1
          fit.trend.overall_v2$group <- "0"
          
          df_CSHCN2 <- as_tibble(fit.trend.CYSHCN_EBDP_v1) %>%
            mutate(
              group = fct_recode(group,
                                 # new = old
                                 "1" = "0",
                                 "2" = "1",
                                 "3" = "2"
              )
            )
          
          trend_combined_v1 <- bind_rows(df_CSHCN2, fit.trend.overall_v2)  # assuming df_overall has “Overall”
          trend_combined_v1$group <- factor(
            trend_combined_v1$group,
            levels = c("0","1","2","3")
          )
          
          
          
          # 4. Re‐plot with linetype mapped to group
          pd <- position_dodge(0.1)
          
          ggplot(trend_combined_v1, aes(x = x,
                                        y = predicted,
                                        group = group,
                                        linetype = group)) +
            geom_line(position = pd) +
            xlab("Year") +
            ylab("Prevalence of DJL") +
            scale_linetype_discrete(labels=c("Overall", "No CSHCN", "CSHCN w/o EBDP", "CSHCN w/ EBDP")) +
            expand_limits(y = 0) +
            scale_y_continuous(labels = scales::percent) +
            scale_x_continuous(breaks=c(0, 1, 2, 3, 4, 5, 6, 7), labels=c("2016", "2017","2018", "2019","2020", "2021", "2022", "2023"))+
            
            theme_classic() +
            theme(
              legend.position = "top",
              legend.title = element_blank()
            )
          ggsave("Figures/time_CYSHCN_EBDP_private_emp_vBW_rr.png", width = 20, height = 20, units = "cm")
          
          
#Create table in Excel
    install.packages("writexl")
    library(writexl)
    
    write_xlsx(trend_combined_v1, "/Users/tiffanylemon/Library/CloudStorage/OneDrive-ArizonaStateUniversity/ASU/Research/6. NSCH/Exhibit2_data.xlsx")
    

          
#Poster figure for Research Day ====
          #Prevalence graph
          
          #Color plot
          ggplot(fit.trend.CYSHCN_EBDP_v1, aes(x, y=predicted, color=group, group=group)) + 
            #geom_ribbon(aes(ymin=conf.low,ymax=conf.high),alpha=0.25)+
            geom_line(position=pd, linewidth = 2.0) +
            #geom_point(position=pd, size=2, shape=21, fill="white", aes(color=group)) + # 21 is filled circle
            #geom_label(aes (label = format(round(predicted*100, 1))),
            # vjust = "outward", hjust = "outward",
            # show.legend = FALSE) +
            xlab("Year") +
            ylab("Prevalence of IDJ") +
            scale_color_manual(name="Children with special health care needs",    # Legend label, use darker colors
                               labels=c("None", "CSHCN w/o EBDP", "CSHCN w/ EBDP"), 
                               values = c(
                                 "0" = "#A9A9A9",       # Dark Gray for "No SHCN"
                                 "1" = "#FFC627", # Gold for "CSHCN w/o EBDP"
                                 "2" = "#8C1D40"   # Maroon for "CSHCN w/ EBDP"
                               )) +                    # Use darker colors, lightness=40
            ggtitle("Prevalence of IDJ in US Households with Child Special Health Care Needs, 2016-2023") +
            expand_limits(y=0) +                        # Expand y range
            scale_y_continuous(labels = scales::percent,
                               limits = c(0, .30))+  # Set y-axis range from 0 to 30) +   
            scale_x_continuous(breaks=c(0, 1, 2, 3, 4, 5, 6, 7), labels=c("2016", "2017","2018", "2019","2020", "2021", "2022", "2023"))+
            #scale_colour_manual(values=cbp2)+
            theme_classic() +
            theme(
              legend.position = "top", 
              legend.title = element_blank(),             # Remove legend title
              legend.text = element_text(size = 20),      # Increase legend text size
              axis.text = element_text(size = 20),        # Increase x and y axis tick label size
              axis.title = element_text(size = 24),       # Increase x and y axis title font size
              plot.title = element_text(size = 30, hjust = 0.5), # Center and increase title size
              panel.grid.major = element_blank(),         # Remove major grid lines
              panel.grid.minor = element_blank()          # Remove minor grid lines
            ) 
          
          ggsave("Figures/research_day_prevalence.png", width = 60, height = 20, units = "cm")
          
          
          # creating a data frame for associations
          research_day <- as_tibble(data.frame(
            IDJ = c("No", "No", "No", "Yes", "Yes", "Yes",
                    "No", "No", "No", "Yes", "Yes", "Yes"),
            CSHCN = c("None", "Yes, without EBDP", "Yes, with EBDP", "None", "Yes, without EBDP", "Yes, with EBDP",
                      "None", "Yes, without EBDP", "Yes, with EBDP", "None", "Yes, without EBDP", "Yes, with EBDP"),
            margin = c(3.58, 5.50, 11.28, 10.56, 9.91, 17.84,
                        4.41, 7.22, 10.35, 8.70, 11.10, 15.36), 
            low_CI = c(3.25, 4.49, 9.85, 8.99, 7.84, 14.58,
                       3.97, 6.09, 8.90, 7.23, 8.59, 12.02),
            high_CI = c(3.91, 6.51, 12.70, 12.12, 11.97, 21.11,
                        4.85, 8.34, 11.80, 10.17, 13.61, 18.71),
            health = c("mental", "mental", "mental", "mental", "mental", "mental",
                       "physical", "physical", "physical", "physical", "physical", "physical"),
            stringsAsFactors = FALSE
          ))
          
          # creating a data frame (mental)
          research_day_ment <- as_tibble(data.frame(
            IDJ = c("No", "No", "No", "Yes", "Yes", "Yes"),
            CSHCN = c("None", "Yes, without EBDP", "Yes, with EBDP", "None", "Yes, without EBDP", "Yes, with EBDP"),
            margin = c(3.58, 5.50, 11.28, 10.56, 9.91, 17.84), 
            low_CI = c(3.25, 4.49, 9.85, 8.99, 7.84, 14.58),
            high_CI = c(3.91, 6.51, 12.70, 12.12, 11.97, 21.11),
            health = c("mental", "mental", "mental", "mental", "mental", "mental"),
            stringsAsFactors = TRUE
          ))
          
          level_order <- c('None', 'Yes, without EBDP', 'Yes, with EBDP') 
          
    
          
          # creating a data frame (physical)
          research_day_phys <- as_tibble(data.frame(
            IDJ = c("No", "No", "No", "Yes", "Yes", "Yes"),
            CSHCN = c("None", "Yes, without EBDP", "Yes, with EBDP", "None", "Yes, without EBDP", "Yes, with EBDP"),
            margin = c(4.41, 7.22, 10.35, 8.70, 11.10, 15.36), 
            low_CI = c(3.97, 6.09, 8.90, 7.23, 8.59, 12.02),
            high_CI = c( 4.85, 8.34, 11.80, 10.17, 13.61, 18.71),
            health = c("physical", "physical", "physical", "physical", "physical", "physical"),
            stringsAsFactors = FALSE
          ))
          
          level_order <- c('None', 'Yes, without EBDP', 'Yes, with EBDP') 
          
          #Graphs
          # Default bar plot - mental 
          RD_mental<- ggplot(research_day_ment, aes(x=factor(CSHCN, levels=level_order), y=margin, fill=IDJ)) + 
          geom_bar(stat="identity", color="black", 
                     position=position_dodge()) +
            geom_errorbar(aes(ymin=low_CI, ymax=high_CI), width=.2,
                          position=position_dodge(.9)) 
          
          print(RD_mental)
          # Finished bar plot
          RD_mental+labs(title="Difference in Predictive Margins for Poor/fair Mental Health", x="Child special health care needs (CSHCN)", y = "Predictive margin (%)")+
            theme_classic() +
            scale_fill_manual(values=c('#999999','#FFC627'))+
            scale_y_continuous(limits = c(0, 25)) # Set the y-axis limits
          
          
          ggsave("Figures/IDJ_results_mental.png", width = 20, height = 20, units = "cm")
          
          
          
          # Default bar plot - physical 
          RD_phys<- ggplot(research_day_phys, aes(x=factor(CSHCN, levels=level_order), y=margin, fill=IDJ)) + 
            geom_bar(stat="identity", color="black", 
                     position=position_dodge()) +
            geom_errorbar(aes(ymin=low_CI, ymax=high_CI), width=.2,
                          position=position_dodge(.9)) 
          
          print(RD_phys)
          # Finished bar plot
          RD_phys+labs(title="Difference in Predictive Margins for Poor/fair Physical Health", x="Child special health care needs (CSHCN)", y = "Predictive margin (%)")+
            theme_classic() +
            scale_fill_manual(values=c('#999999','#FFC627'))+
            scale_y_continuous(limits = c(0, 25)) # Set the y-axis limits
          
          ggsave("Figures/IDJ_results_phys.png", width = 20, height = 20, units = "cm")
          