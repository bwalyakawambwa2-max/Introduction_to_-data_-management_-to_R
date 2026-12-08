
#..............................................................................#
#Clear environment
#------------------------------------------------------------------------------#

rm(list = ls() )
#..............................................................................#
#1 LOAD THE REQUIRED PACKAGES FOR THIS SESSION 
#..............................................................................#
# Install and load packages used during the training
if (!require("pacman")) install.packages("pacman")
pacman::p_load(
  here,       # helps manage file paths relative to the R project
  tidyverse,  # data manipulation, tidying, visualisation and reading .csv files
  janitor,    # cleaning variable names and simple tabulations
  readxl,     # importing Excel .xls and .xlsx files
  haven,      # importing Stata .dta files
  lubridate,  # working with dates and times
  sf,         # modern spatial data objects
  sp,         # older S4 spatial data objects
  S7,         # newer R object-oriented system
  shiny,       # building interactive dashboards
  here,
  tidyverse,
  janitor,
  readxl,
  haven,
  dbplyr,
  lubridate, #Helps with formatting dates.
  stringr,
  writexl,    # export data to Excel
  flextable,  # create formatted tables
  officer,# export formatted tables to Word
  labelled,#used to labell packages.
)
# library(flextable)
# library( dbplyr)
#?str_trim

# str_trim(combined_data, side = c("both", "left", "right"))
# str_squish(combined_data)

#..............................................................................#
# 2. CREATE WORKING FOLDER
#..............................................................................#

if(!dir.exists("Data")) dir.create("Data")
if(!dir.exists("Scripts")) dir.create("Scripts")
if(!dir.exists("outputs")) dir.create("outputs")
if(!dir.exists("outputs/follow_up")) dir.create("outputs/follow_up")

#..............................................................................#
# 3.IMPORT DATASETS
#..............................................................................#

census_raw <- read_csv("Data/01_census_data.csv") %>% 
  clean_names()
mfs_raw <- read_csv( "Data/02_mfs_data.csv") %>% 
  clean_names()
sput_elig_raw <- read_csv( "Data/03_sputum_eligible_data.csv") %>% 
  clean_names()
sput_results_raw <- read_csv("Data/04_sputum_results_long.csv") %>% 
  clean_names()

#------------------------------------------------------------------------------#
# 4] CREATE ONE COMBINED DATASET
#------------------------------------------------------------------------------#
#step1; census +mfs
census_mfs <- census_raw %>% left_join(mfs_raw,by="pin")
view(mfs_raw)

#step 2 :(census+ mfs) +sput_elig
census_mfs_spt <- census_mfs %>% left_join(sput_elig_raw,by="pin")
view(census_mfs_spt)

#step 3(census +mfs+sput_elig)+results
#The sputum results data is in long format so we have to convert first to wider format

sput_results_wide <- sput_results_raw %>% 
  pivot_wider(id_cols=pin,
              names_from = sputum_sample,
              values_from = -c(pin,sputum_sample) )
view(sput_results_wide)

#what if?
sput_results_wide_2 <- sput_results_raw %>% 
  pivot_wider(id_cols=pin,
              names_from = sputum_sample,
              values_from = -c(pin,sputum_sample),
              names_glue = "{sputum_sample}_{.value}"
              ) %>% 
clean_names()
glimpse(sput_results_wide_2)
slice_head(sput_results_wide_2)
dim(sput_results_wide_2)
names(sput_results_wide_2)


#step 4 (census+mfs+sput_elig)=sputum _results
combined_data <-  census_mfs_spt %>% 
  left_join(sput_results_wide_2,
            by = "pin")
glimpse(combined_data)
glimpse(combined_data)

#join

combined_data <- census_raw %>% 
  left_join(mfs_raw,by ="pin") %>% 
  left_join(sput_elig_raw,by ="pin") %>%
  left_join(sput_results_wide_2,by ="pin")

#------------------------------------------------------------------------------#
# 5] STANDARDISE VARIABLES
#------------------------------------------------------------------------------#

  #Date cleaning

#library(lubridate)
#library(stringr)

#combined_data <- combined_data|>
 # mutate(
  #  census_date = str_trim(census_date),
   # census_date_clean = parse_date_time(
    #  census_date,
     # orders = c("dmy", "mdy", "ymd")
    #) |>
     # as.Date()
  #)
#check what failed
#combined_data |>  
 # filter(!is.na(census_date),is.na(census_date_clean)) |>  
  #select(pin,census_date)

#check what failed

#---------------------------------------------------------------------#
# 5] STANDARDISE VARIABLES
#---------------------------------------------------------------------#
#1] Dealing with dates
combined_data <- combined_data |>
  mutate(
    census_date = str_trim(census_date),
    census_date_clean = parse_date_time(
      census_date,
      orders = c("dmy", "mdy", "ymd")
    ) |>
      as.Date()
  )
#check what failed

combined_data |>  
  filter(!is.na(census_date),is.na(census_date_clean)) |>  
  select(pin,census_date)


# lets standardize the variables now after dealing with the dates

standardised_data <- combined_data %>%
  mutate(
    #0]enumerated
    enumerated = "Yes",
    #1] creating a variable called age group
    census_age_grp = case_when(
      census_age < 15 ~ "<15",
      census_age >= 15 & census_age <= 17 ~ "15 - 17",
      census_age >= 18 & census_age <= 24 ~ "18 - 24",
      census_age >= 25 & census_age <= 29 ~ "25 - 29",
      census_age >= 30 & census_age <= 39 ~ "30 - 39",
      census_age >= 40 & census_age <= 49 ~ "40 - 49",
      census_age >= 50 & census_age <= 59 ~ "50 - 59",
      census_age >= 60 ~ "60+",
      TRUE ~ NA_character_
    ),
    #2]census sex
    census_sex = factor(census_sex, levels = c(1, 2),
                        labels = c("Male", "Female")),
    
    #3]census eligibility
    census_eligible = factor(census_eligible, levels = c(1, 2),
                             labels = c("Yes", "No")),
    #4]census invited
    census_invited = factor(census_invited, levels = c(1, 2),
                            labels = c("Yes", "No")),
    #5]census consent
    census_consent = factor(census_consent, levels = c(1, 2, 3),
                            labels = c("Yes", "Not at home", "Refused")),
    #6]census assent
    census_assent = factor(census_assent, levels = c(1, 2, 3),
                           labels = c("Yes", "Not at home", "Refused")),
    
    #7]reception in consent
    reception_in_consent = factor(reception_in_consent , levels = c(1, 2),
                                 labels = c("Yes", "No")),
    
    #8] TB symptoms
    across(
      c(symp_cough, symp_fever, symp_chestpain,
        symp_nightsweats, symp_weightlost),
      ~ factor(.x, levels = c(1, 2), labels = c("Yes", "No"))
    ),
    
    #9] Chest x-ray
    cxr_field_taken.x = factor( cxr_field_taken.x, levels = c(1, 2),
                             labels = c("Yes", "No")),
    
    #10] Sputum eligiblity status
    sputum_eligible_status = factor(
      sputum_eligible_status,
      levels = c(1, 2, 8),
      labels = c("Sputum eligible", "Not sputum eligible", "Pending")
    ),
    
    #11] Container issued
    across(
      c(s1_sputum_container_given, s2_sputum_container_given),
      ~ factor(.x, levels = c(1, 2), labels = c("Yes", "No"))
    ),
    
    #12] Sputum collected
    across(
      c(s1_sputum_field_done, s2_sputum_field_done),
      ~ factor(.x, levels = c(1, 2, 4),
               labels = c("Sample provided",
                          "Not provided",
                          "Still to be collected"))
    ),
    # 13] Quality of the sample
    across(
      c(s1_gxp_sample_appearance, s2_gxp_sample_appearance),
      ~ factor(.x, levels = c(1, 2, 3, 4, 5, 8),
               labels = c("Mucoid", "Salivary", "Watery",
                          "Bloody", "Visible food particles", "Other"))
    )
 #labelling the variables
) %>% 
  
  set_variable_labels(
    pin                       = "Participant unique identifier",
    census_age                = "Age in years at census",
    census_sex                = "Sex",
    census_eligible           = "Eligible to participate",
    census_invited            = "Invited to participate",
    census_consent            = "Participant consent",
    census_assent             = "Parental consent/assent",
   # receptionin_date          = "Date participant attended reception",
    #receptionin_consent       = "Consent recorded at reception",
    sputum_eligible_status    = "Sputum eligibility status",
    s1_sputum_container_given = "S1 container given",
    s1_sputum_field_done      = "S1 sample provided",
    s1_gxp_sample_volume      = "S1 sample volume",
    s1_gxp_sample_appearance  = "S1 sample appearance",
    s1_gxp_test_result_txt    = "S1 GeneXpert result",
    s2_sputum_container_given = "S2 container given",
    s2_sputum_field_done      = "S2 sample provided",
    s2_gxp_sample_volume      = "S2 sample volume",
    s2_gxp_sample_appearance  = "S2 sample appearance",
    s2_gxp_test_result_txt    = "S2 GeneXpert result"
  )
#------------------------------------------------------------------------------#
#6] defining indicators 
#-----------------------------------------------------------------------------#

monitoring_indicators <- standardised_data |> 
  mutate(
    #1]Enumerated
    enumerated = enumerated =="Yes",
    #2] invited 
    invited = census_invited =="Yes",
    #3 Eligible
    eligible =census_eligible =="Yes",
    
    #3Attended
    attended = reception_in_av_pin ==1,
    
    #4]consent
    consented = reception_in_consent =="Yes",
    
    # 5]screened for TB symptoms
     Screened = if_any(c(symp_weightlost,symp_nightsweats,symp_chestpain,symp_fever,symp_cough),~!is.na(.x)
                       ),
    
    #6] cxr done	
    cxr_field_done = !is.na(cxr_field_taken.x),
    
    #]screened for TB symptoms and or had cxr done 
    #symp_cxr_done = cxr_field_done
    
    #7] sputum eligible among those who had cxr done 
    
    sputum_eligible = cxr_field_taken.x == "Sputum eligible",
    
    #8] sputum eligible among those who consented	
    sputum_eligible = sputum_eligible_status == "Sputum eligible",
    
    #9] container given
    s1_container_given = s1_sputum_container_given == "Yes",
    s2_container_given = s2_sputum_container_given == "Yes",
    
    #10] sample provided
    s1_sample_provided = s1_sputum_field_done == "Sample provided",
    s2_sample_provided = s2_sputum_field_done == "Sample provided",
    
    #11] volume and appearance recorded
    s1_volume_recorded = !is.na(s1_gxp_sample_volume),
    s2_volume_recorded = !is.na(s2_gxp_sample_volume),
    
    #11] volume okay
    s1_volume_ok = s1_gxp_sample_volume >= 1,
    s2_volume_ok = s2_gxp_sample_volume >= 1,
    
    #12] gxp processed
    s1_gxp_processed = !is.na(s1_gxp_test_date),
    s2_gxp_processed = !is.na(s2_gxp_test_date),
    
    #13] result recorded
    s1_result_recorded = !is.na(s1_gxp_test_result_txt),
    s2_result_recorded = !is.na(s2_gxp_test_result_txt)
			)	
			

#code by Thomas 
# monitoring_indicators <- standardised_data |>
#   mutate(
#     #1] enumerated
#     enumerated = enumerated=="Yes",
#     #2] invited
#     invited = census_invited =="Yes",
#     #3]Attended reception
#     attended = reception_in_av_pin ==1,
#     #4] consented
#     consented = reception_in_consent == "Yes",
#     #5] screened for TB symptoms
#     # screened = !is.na(symp_date),
#     #I purposefully dropped date so that we can learn a new function
#     screened = if_any(c(symp_cough, symp_fever, symp_chestpain,
#                         symp_nightsweats, symp_weightlost),
#                       ~ !is.na(.x)
#     ),
#     #6] cxr done
#     cxr_field_done = !is.na(cxr_field_date),
#     
#     #7] sputum eligible
#     sputum_eligible = sputum_eligible_status == "Sputum eligible",
#     
#     #9] container given
#     s1_container_given = s1_sputum_container_given == "Yes",
#     s2_container_given = s2_sputum_container_given == "Yes",
#     
#     #10] sample provided
#     s1_sample_provided = s1_sputum_field_done == "Sample provided",
#     s2_sample_provided = s2_sputum_field_done == "Sample provided",
#     
#     #11] volume and appearance recorded
#     s1_volume_recorded = !is.na(s1_gxp_sample_volume),
#     s2_volume_recorded = !is.na(s2_gxp_sample_volume),
#     
#     #11] volume okay
#     s1_volume_ok = s1_gxp_sample_volume >= 1,
#     s2_volume_ok = s2_gxp_sample_volume >= 1,
#     
#     #12] gxp processed
#     s1_gxp_processed = !is.na(s1_gxp_test_date),
#     s2_gxp_processed = !is.na(s2_gxp_test_date),
#     
#     #13] result recorded
#     s1_result_recorded = !is.na(s1_gxp_test_result_txt),
#     s2_result_recorded = !is.na(s2_gxp_test_result_txt)
#   )
  

#------------------------------------------------------------------------------#
# 7] CALCULATE PROCESS AND EPI INDICATORS
#------------------------------------------------------------------------------#
# output <- monitoring_indicators |> 
#   summarise( 
#     #1] Enumerated
#     #----------------
#     #Numerator
#     enumerated_num = sum(enumerated, na.rm = "True"),
#     #Denominator
#     enumerated_deno = sum(enumerated, na.rm = "True"),
#     #percentage
#     pct_enumerated = 100 * enumerated_num / eligible_deno,
#     
#     #2]Invited 
#     
#     #Numerator
#     invited_num = sum(invited, na.rm = "True"),
#     #Denominator
#     invited_deno = sum(eligible, na.rm = "True"),
#     #percentage
#     pct_invited = 100 * invited_num / eligible_deno,
#     
#     #3]attended reception
#     #Numerator
#     attended_num = sum( attended , na.rm = "True"),
#     #Denominator
#     attended_deno = sum(invited, na.rm = "True"),
#     #percentage
#     pct_attended = 100 *  attended_num / invited_deno,
#     
#     #4] consented
#     
#     #Numerator
#     consented_num = sum(consented, na.rm = "True"),
#     #Denominator
#     consented_deno = sum(Attended, na.rm = "True"),
#     #percentage
#     pct_enumerated = 100 * consented_num / Attended_deno,
#     
#     #5] screened for TB symptoms
#     
#     #Numerator
#     Screened_num = sum(Screened, na.rm = "True"),
#     #Denominator
#     Screened_deno = sum(consented, na.rm = "True"),
#     #percentage
#     pct_enumerated = 100 * Screened_num / consented_deno,
#     
#     #6] cxr done
#     
#     #Numerator
#     cxr_field_taken.x_num = sum(cxr_field_taken.x, na.rm = "True"),
#     #Denominator
#     eligible_deno = sum(consented, na.rm = "True"),
#     #percentage
#     pct_enumerated = 100 * cxr_field_done/ consented_deno,
#     
#     #7]sputum eligible among those who had cxr done and or screened for TB symptoms
#     
#     #Numerator
#     sputum_eligible_num = sum(sputum_eligible, na.rm = "True"),
#     #Denominator
#     eligible_deno = sum( cxr_field_taken.x, na.rm = "True"),
#     #percentage
#     pct_enumerated = 100 * cxr_field_done/ cxr_field_done_deno,
#     
#     #8]sputum eligible among those who consented
#     
#     #Numerator
#     enumerated_num = sum(sputum_eligible, na.rm = "True"),
#     #Denominator
#     eligible_deno = sum(consented, na.rm = "True"),
#     #percentage
#     pct_enumerated = 100 * sputum_eligible_num / consented_deno,
#     
#     #9]container given
#     
#     #Numerator
#     enumerated_num = sum(enumerated, na.rm = "True"),
#     #Denominator
#     eligible_deno = sum(eligible, na.rm = "True"),
#     #percentage
#     pct_enumerated = 100 * enumerated_num / eligible_deno,
#     
#     #10] sample provided
#     #Numerator
#     enumerated_num = sum(enumerated, na.rm = "True"),
#     #Denominator
#     eligible_deno = sum(eligible, na.rm = "True"),
#     #percentage
#     pct_enumerated = 100 * enumerated_num / eligible_deno,
#     
#     #11]volume and appearance recorded
#     
#     #12]Numerator
#     enumerated_num = sum(enumerated, na.rm = "True"),
#     #Denominator
#     eligible_deno = sum(eligible, na.rm = "True"),
#     #percentage 
#     pct_enumerated = 100 * enumerated_num / eligible_deno,
#     
#     #13] gxp processed
#     #Numerator
#     enumerated_num = sum(enumerated, na.rm = "True"),
#     #Denominator
#     eligible_deno = sum(eligible, na.rm = "True"),
#     #percentage
#     pct_enumerated = 100 * enumerated_num / eligible_deno,
#     
#     # 14]result recorded
#     
#     #Numerator
#     enumerated_num = sum(enumerated, na.rm = "True"),
#     #Denominator
#     eligible_deno = sum(eligible, na.rm = "True"),
#     #percentage
#     pct_enumerated = 100 * enumerated_num / eligible_deno,
#   )
# 



#---------------------------------------------------------------------#
# 7] CALCULATE PROCESS AND EPI INDICATORS- code by Thomas 
#---------------------------------------------------------------------#
output <- monitoring_indicators |>
  summarise(
    #1] Enumerated
    #---------------
    #Numerator
    enumerated_num = sum(enumerated, na.rm = TRUE),
    #Denominator
    enumerated_deno = sum(enumerated, na.rm = TRUE),
    #percentage
    pct_enumerated = 100 * enumerated_num / enumerated_deno,
    
    #2] Invited
    #---------------
    #Numerator
    invited_num = sum(invited, na.rm = TRUE),
    #Denominator
    invited_deno = sum(eligible, na.rm = TRUE),
    #percentage
    pct_invited = 100 * invited_num / invited_deno,
    
    #3] attended reception
    #----------------------
    #Numerator
    attended_num = sum(attended, na.rm = TRUE),
    #Denominator
    attended_deno = sum(invited, na.rm = TRUE),
    #percentage
    pct_attended = 100 * attended_num / attended_deno,
    
    #2] consented
    #------------
    #Numerator
    consented_num = sum(consented, na.rm = TRUE),
    #Denominator
    consented_deno = sum(attended, na.rm = TRUE),
    #percentage
    pct_consented = 100 * consented_num / consented_deno,
    
    # screened for TB symptoms
    #----------------------------
    #Numerator
    Screened_num = sum(Screened, na.rm = TRUE),
    #Denominator
    screened_deno = sum(consented, na.rm = TRUE),
    #percentage
    pct_screened = 100 * Screened_num / screened_deno,
    
    # cxr done
    #----------------------------
    #Numerator
    cxr_done_num = sum(cxr_field_done, na.rm = TRUE),
    #Denominator
    cxr_done_deno = sum(consented, na.rm = TRUE),
    #percentage
    pct_cxr_done = 100 * cxr_done_num / cxr_done_deno,
    
    # sputum eligible among those who had cxr done
    # and or screened for TB symptoms
    #---------------------------------------------
    #Numerator
    sputum_elig_num1 = sum(sputum_eligible, na.rm = TRUE),
    #Denominator
    sputum_elig_deno1 = sum(symp_cxr_done, na.rm = TRUE),
    #percentage
    pct_sputum_elig1 = 100 * sputum_elig_num1 / sputum_elig_deno1,
    
    # sputum eligible among those who consented
    #---------------------------------------
    #Numerator
    sputum_elig_num2 = sum(sputum_eligible, na.rm = TRUE),
    #Denominator
    sputum_elig_deno2 = sum(consented, na.rm = TRUE),
    #percentage
    pct_sputum_elig2 = 100 * sputum_elig_num2 / sputum_elig_deno2,
    
    # container given
    #----------------------------
    # S1]
    #Numerator
    container_given_num1 = sum(s1_container_given, na.rm = TRUE),
    #Denominator
    container_given_deno1 = sum(sputum_eligible, na.rm = TRUE),
    #percentage
    pct_container_given1 = 100 * container_given_num1 /container_given_deno1,
    
    # S2]
    #Numerator
    container_given_num2 = sum(s2_container_given, na.rm = TRUE),
    #Denominator
    container_given_deno2 = sum(sputum_eligible, na.rm = TRUE),
    #percentage
    pct_container_given2 = 100 * container_given_num2 /container_given_deno2,
    
    # sample provided
    #----------------------------
    # S1]
    #Numerator
    sample_provided_num1 = sum(s1_sample_provided, na.rm = TRUE),
    #Denominator
    sample_provided_deno1 = sum(s1_container_given, na.rm = TRUE),
    #percentage
    pct_sample_provided1 = 100 * sample_provided_num1 /sample_provided_deno1,
    
    # S2]
    #Numerator
    sample_provided_num2 = sum(s2_sample_provided, na.rm = TRUE),
    #Denominator
    sample_provided_deno2 = sum(s2_container_given, na.rm = TRUE),
    #percentage
    pct_sample_provided2 = 100 * sample_provided_num2 /sample_provided_deno2,
    
    # volume and or appearance recorded
    #----------------------------------
    # S1]
    #Numerator
    vol_app_recorded_num1 = sum(s1_app_vol_recorded, na.rm = TRUE),
    #Denominator
    vol_app_recorded_deno1 = sum(s1_sample_provided, na.rm = TRUE),
    #percentage
    pct_vol_app_recorded1 = 100 * vol_app_recorded_num1 /vol_app_recorded_deno1,
    
    # S2]
    #Numerator
    vol_app_recorded_num2 = sum(s2_app_vol_recorded, na.rm = TRUE),
    #Denominator
    vol_app_recorded_deno2 = sum(s2_sample_provided, na.rm = TRUE),
    #percentage
    pct_vol_app_recorded2 = 100 * vol_app_recorded_num2 /vol_app_recorded_deno2,
    
    # gxp processed
    #----------------------------
    # S1]
    #Numerator
    gxp_processed_num1 = sum(s1_gxp_processed, na.rm = TRUE),
    #Denominator
    gxp_processed_deno1 = sum(s1_sample_provided, na.rm = TRUE),
    #percentage
    pct_gxp_processed1 = 100 * gxp_processed_num1 /gxp_processed_deno1,
    
    # S2]
    #Numerator
    gxp_processed_num2 = sum(s2_gxp_processed, na.rm = TRUE),
    #Denominator
    gxp_processed_deno2 = sum(s2_sample_provided, na.rm = TRUE),
    #percentage
    pct_gxp_processed2 = 100 * gxp_processed_num2 /gxp_processed_deno2,
    
    # result recorded
    #----------------------------
    # S1]
    #Numerator
    result_recorded_num1 = sum(s1_result_recorded, na.rm = TRUE),
    #Denominator
    result_recorded_deno1 = sum(s1_gxp_processed, na.rm = TRUE),
    #percentage
    pct_gxp_result_recorded1 = 100 * result_recorded_num1 /result_recorded_deno1,
    
    # S2]
    #Numerator
    result_recorded_num2 = sum(s2_result_recorded, na.rm = TRUE),
    #Denominator
    result_recorded_deno2 = sum(s2_gxp_processed, na.rm = TRUE),
    #percentage
    pct_gxp_result_recorded2 = 100 * result_recorded_num2 /result_recorded_deno2,
    
  )
#------------------------------------------------------------------------------#
# 8] INDETIFY RECORDS BREAKING THE EXPECTED PROCESS
#------------------------------------------------------------------------------#


#code sent
#See you in a few minutes

circle1 <- c(radius = 1,
             circumference = 2*pi*1,
             area = pi*1^2)
circle6 <- c(radius = 6,
             circumference = 2*pi*6,
             area = pi*6^2)
circle1
circle6


area_cirum_formula <- function(radius){
  circumference = 2*pi*radius
  area = pi*radius^2
  
  return(c(radius = radius,
           circumference = circumference,
           area = area))
}
#call the function
area_cirum_formula(6)
area_cirum_formula(0.66)


#create a helping function (to caculate the %)  
prcnt <- function(numerator, denominator) {
  ifelse(
    denominator == 0 | is.na(denominator),
    paste0(numerator, " (NA)"),
    paste0(numerator, " (", round(100 * numerator / denominator, 1), "%)")
  )
}

#Process table
process_table <- function(data, group_vars = character(0)) {
  data |>
    group_by(across(all_of(group_vars))) |>
    summarise(
      enumerated = n(),
      eligible = sum(eligible, na.rm = TRUE),
      invited = sum(invited, na.rm = TRUE),
      attended_reception = sum(attended, na.rm = TRUE),
      consented = sum(consented, na.rm = TRUE),
      screened = sum(screened, na.rm = TRUE),
      sputum_eligible = sum(sputum_eligible, na.rm = TRUE),
      .groups = "drop"
    ) |>
    transmute(
      across(all_of(group_vars)),
      enrolled = prcnt (enumerated, enumerated),
      eligible = prcnt(eligible, enumerated),
      invited = prcnt (invited, eligible),
      attended_reception = prcnt (attended, invited),
      consented = prcnt (consented, attended_reception),
      screened = prcnt (screened, consented),
      sputum_eligible = prcnt (sputum_eligible, screened)
    )
}

process_table(monitoring_indicators)
process_table(monitoring_indicators, "pin_community_code")
process_table(monitoring_indicators, "census_sex")
process_table(monitoring_indicators, c("pin_community_code","census_sex"))


#------------------------------------------------------------------------------#
# 9] EXPORT RECORDS TO RESOLVE
#------------------------------------------------------------------------------#


#---------------------------------------------------------------------#
# 10] PRODUCE SUMMARY INDICATORS
#---------------------------------------------------------------------#



