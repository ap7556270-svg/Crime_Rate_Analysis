# Step 1: Load required libraries
library(dplyr)
library(ggplot2)
library(readr)
library(corrplot)
library(factoextra)
library(tidyr)
library(lubridate)
library(stringr)
library(scales)

# Step 2: Set working directory
setwd("D:/R_Project/Crime_Rate_Analysis")   

# Step 3: Load the dataset
crime_data <- read_csv("data/raw/Indian_Crimes_Dataset.csv")

# Step 4: View the first few rows
head(crime_data)

# Data Cleaning & Preparation

# Step 1: Read dataset
crime_data <- read_csv("data/raw/Indian_Crimes_Dataset.csv")

# Step 2: Inspect
glimpse(crime_data)

# Step 3: Select useful columns
crime_data <- crime_data %>%
  select(City, `Crime Code`, `Crime Description`, `Victim Age`, 
         `Victim Gender`, `Weapon Used`, `Crime Domain`, 
         `Police Deployed`, `Case Closed`, `Date of Occurrence`)

# Step 4: Clean column names
names(crime_data) <- c("City", "CrimeCode", "CrimeDescription", "VictimAge", 
                       "VictimGender", "WeaponUsed", "CrimeDomain", 
                       "PoliceDeployed", "CaseClosed", "DateOccurrence")

# Step 5: Convert date to Date format
crime_data$DateOccurrence <- dmy_hm(crime_data$DateOccurrence)

# Step 6: Handle missing values
sum(is.na(crime_data))
crime_data <- crime_data %>%
  filter(!is.na(City) & !is.na(CrimeDescription))

# Step 7: Standardize text
crime_data$City <- str_to_title(trimws(crime_data$City))
crime_data$VictimGender <- factor(crime_data$VictimGender, levels = c("M", "F"))

# Step 8: Save cleaned data
write_csv(crime_data, "data/processed/cleaned_crime_data.csv")

# Step 9: Summary output
cat("Cleaning complete. Rows:", nrow(crime_data), "\n")
cat("Unique cities:", length(unique(crime_data$City)), "\n")
