
#IMPORTING DATASETS TO BE USED IN THE SESSION.
#using Base R 
# 1.csv file, and name it census_data

#install.packages(readr)

census_data <- read.csv(file = "Data/01_census_data.csv", header = T, sep = "," )

#Explore thes structure of the data
dim(census_data)
str(census_data)
class(census_data)


#load the required packages for this session 
library(readr)
census_data <- read.csv(file = "Data/01_census_data.csv", header = T, sep = "," )
read_csv()


#installing Library for X.sl file 
#install.packages("readxl")
library(readxl)
census_data <- read_excel("Data/01_census_data.xlsx")
read_xlsx()

#load data using 

install.packages("haven")
library(haven)
census_data <- read_dta("Data/01_census_data.dta")

#install packages 
# =============================================================================
# INSTALL AND LOAD PACKAGES FOR THE R TRAINING
# =============================================================================
# We will use p_load() from the pacman package.
# p_load() installs a package if it is not already installed,
# and loads it if it is already available.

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
  officer     # export formatted tables to Word
)
library(flextable)


#introduction to tidyverse library.
#load libraraies everytime 
# Data management in R
#daata.tabke package - this is very good for genomic data.






