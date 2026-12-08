# Ensure the pacman package is installed
if (!require("pacman")) install.packages("pacman")

# Install and load packages used during the training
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
  lubridate,
  writexl,    # export data to Excel
  flextable,  # create formatted tables
  officer,     # export formatted tables to Word
  dplyr
)

library(dplyr)

#create main folders 
if(!dir.exists("Data")) dir.create("Data")
if(!dir.exists("Scripts")) dir.create("Scripts")
if(!dir.exists("outputs")) dir.create("outputs")

#load data using reader_csv
census_data <- read.csv(file = "Data/01_census_data.csv" )   

#explore the structure of the data
dim(census_data)
str(census_data)
class(census_data)
names(census_data)
head(census_data)
tail(census_data)

#tidyverse
glimpse(census_data)
slice_head(census_data,n = 10)
slice_tail(census_data, n=10)
slice_min(census_data,census_data$Census_Age)


#renaming 
census_data %>% rename(Pin = PIN_Community_code,
                       Age=Census_Age,
                       zone=Census_zone_number,
                       consent=Census_Consent,
                      block =Census_block_number,
                    date = Census_date,
                     Assent  = Census_Assent
                       )
#What if
census_data %>% rename(pIN_Community_code = PIN_Community_code,
                       census_Age=Census_Age,
                       census_zone_numbe=Census_zone_number,
                       census_Consent=Census_Consent,
                      census_block_number =Census_block_number,
                       census_date = Census_date,
                      census_Assent  = Census_Assent
)

#use janitor package for cleaning up the data 
census_data3 <- census_data %>% 
  clean_names()
names(census_data3)
names(census_data)

#make new varialble - dplyr::mutate()
census_data3 <- census_data3 %>% 
 mutate(census_age_grp=
          case_when(census_age<15 ~"<15",
                    census_age>=15 & census_age <=17 ~ "15-17",
                    census_age>=18 &  census_age <=24 ~ "18-24",
                    census_age>=25 &  census_age <=29 ~ "25-29",
                    census_age>=30 &  census_age <=39 ~ "30-39",
                    census_age>=40 &  census_age <=49 ~ "40-49",
                    census_age>=50 &  census_age <=59 ~ "50-59",
                    census_age>=60 ~ "60+"
                    TRUE ~NA_character_
          )
        )
#extract variables in diplyr using dplyr:select()

census_data %>% 
  select(
    pin,
    Census_Age,
    Census_Sex
  )

#select from census_data3, ensure the names are the same.
census_data3 %>% 
  select(
    pin,
    census_age,
    census_age_grp,
    census_sex
  )

#dot dot dot property.



#sumarize

census_data3 %>% 
  summarise(mean_age= mean(census_age),
           min_age=min(census_age),
           max_age= max(census_age),
           age_quntile = quantile(census_age )
           )
 
quantile(census_data3$census_age)

#group By 

census_data3 %>% 
  group_by(census_sex,pin_community_code) %>% 
  summarise(mean_age= mean(census_age),
             min_age=min(census_age),
             max_age= max(census_age)
             #age_quantile = quantile(census_age )
  )

 
#count
census_data3 %>% 
  count(census_sex,census_age_grp)

census_data3 %>% 
  count(census_age,census_age_grp)

census_data3 %>% 
  count(census_age >=15)

#filter 
#COUNT THE NUMBER OF MALES AND FEMALES 
#AMONG THOSE WHO ARE 15 YEARS+

census_data3 %>% 
  filter(census_age >= 15) %>% 
  count(census_sex,pin_community_code )


#names(census_data3) how to find valuable names for the data (valuables or objects )



#Day 2 group work 

         