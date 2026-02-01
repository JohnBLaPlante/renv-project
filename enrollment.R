#
# 24-25 Weekly Data Wrangling Script
# Lowellville Local Schools
# Test For Git +1 +2

# John LaPlante
# Data Consultant
# https://johnblaplante.com
# (330) 881-1661

library(tidyverse) # Tidyverse package to load and clean data
library(lubridate) # Lubridate package to work with dates
library(writexl) # Writexl package to write out datasets in XLS format
library(readxl) # Readxl package to read in XLS files
library(readr)
library(data.table)
library(odbc)
library(bigrquery)
library(googlesheets4)

not_all_na <- function(x) any(!is.na(x))


#ENROLLMENT
#
print("Enrollment")
#
# All Files from Ad-Hoc Export in DASL, "20-21 Enrollment" under "My Reports"
# These files are yearly compilations of weekly enrollment exports
#

# 25-26 Export

ssid_2526 <- read.csv("rawdata/ssid_2526.csv", stringsAsFactors = FALSE) %>%
  filter(StateStudentId != "") %>%
  mutate(StateStudentId = toupper(StateStudentId)) %>%
  distinct()

enroll_2526 <- read.csv(
  "rawdata/enrollment_2526_raw.csv",
  stringsAsFactors = FALSE
) %>%
  mutate(StudentEmail = tolower(StudentEmail)) %>%
  left_join(ssid_2526, by = "StudentNumber")

enroll_2526$Week <- mdy(enroll_2526$Week) #read Week as date

enroll_2526$Ethnicity <- case_when(
  enroll_2526$Ethnicity == "B" ~ "Black",
  enroll_2526$Ethnicity == "W" ~ "White",
  enroll_2526$Ethnicity == "H" ~ "Hispanic",
  enroll_2526$Ethnicity == "M" ~ "Multiracial",
  enroll_2526$Ethnicity == "A" ~ "Asian",
  enroll_2526$Ethnicity == "P" ~ "Pacific",
  enroll_2526$Ethnicity == "I" ~ "Indian"
)

enroll_2526$Status <- case_when(
  enroll_2526$Status == "A" ~ "Resident",
  enroll_2526$Status == "ESC" ~ "ESC",
  enroll_2526$Status == "GR" ~ "Graduate",
  enroll_2526$Status == "I" ~ "Inactive",
  enroll_2526$Status == "JVSA" ~ "CareerCenter-A",
  enroll_2526$Status == "JVSO" ~ "CareerCenter-O",
  enroll_2526$Status == "NON" ~ "NonResident",
  enroll_2526$Status == "OEI" ~ "OpenEnrIn",
  enroll_2526$Status == "OEO" ~ "OpenEnrOut",
  enroll_2526$Status == "OUT" ~ "OutOther",
  enroll_2526$Status == "PAR" ~ "Parochial",
  TRUE ~ "Other"
)

enroll_2526$Gender <- case_when(
  enroll_2526$Gender == "F" ~ "Female",
  enroll_2526$Gender == "M" ~ "Male"
)

enroll_2526$Disability <- case_when(
  enroll_2526$Disability == "**" ~ "None",
  enroll_2526$Disability == "1" ~ "Multiple",
  enroll_2526$Disability == "10" ~ "Specific Learning",
  enroll_2526$Disability == "12" ~ "Autism",
  enroll_2526$Disability == "13" ~ "Traumatic Brain",
  enroll_2526$Disability == "14" ~ "Other-Major",
  enroll_2526$Disability == "15" ~ "Other-Minor",
  enroll_2526$Disability == "16" ~ "Dev Delay",
  enroll_2526$Disability == "2" ~ "Deaf-Blindness",
  enroll_2526$Disability == "3" ~ "Deafness",
  enroll_2526$Disability == "4" ~ "Visual",
  enroll_2526$Disability == "5" ~ "Speech/Language",
  enroll_2526$Disability == "6" ~ "Orthopaedic",
  enroll_2526$Disability == "8" ~ "Emotional",
  enroll_2526$Disability == "9" ~ "Intellectual"
)

enroll_2526$LEP <- case_when(
  enroll_2526$LEP == "N" ~ "Not EL",
  enroll_2526$LEP == "Y" ~ "Yes, 2+ Years",
  enroll_2526$LEP == "S" ~ "Yes, 2nd year",
  enroll_2526$LEP == "M" ~ "Yes, Trial",
  enroll_2526$LEP == "L" ~ "Yes, 1st Year"
)

enroll_2526$X504Plan <- case_when(
  enroll_2526$X504Plan == "N" ~ "No",
  enroll_2526$X504Plan == "Y" ~ "Yes"
)

