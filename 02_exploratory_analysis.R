#Exploratory Data Analysis (EDA)

# Step 1: Load libraries
library(dplyr)
library(ggplot2)
library(readr)
library(lubridate)
library(scales)

# Step 2: Read cleaned data
crime_data <- read_csv("data/processed/cleaned_crime_data.csv")

# Step 3: Basic summary
cat("Rows:", nrow(crime_data), "\n")
cat("Unique Cities:", length(unique(crime_data$City)), "\n")

summary(crime_data)

# Step 4: Top 10 cities by total crimes
crime_by_city <- crime_data %>%
  group_by(City) %>%
  summarise(TotalCrimes = n()) %>%
  arrange(desc(TotalCrimes)) %>%
  head(10)

# Visualization: Top 10 cities
ggplot(crime_by_city, aes(x = reorder(City, TotalCrimes), y = TotalCrimes, fill = City)) +
  geom_bar(stat = "identity") +
  coord_flip() +
  labs(title = "Top 10 Cities with Highest Crime Counts", x = "City", y = "Number of Crimes") +
  theme_minimal()

# Step 5: Crime Domain distribution
crime_domain <- crime_data %>%
  group_by(CrimeDomain) %>%
  summarise(Total = n()) %>%
  arrange(desc(Total))

ggplot(crime_domain, aes(x = reorder(CrimeDomain, Total), y = Total, fill = CrimeDomain)) +
  geom_bar(stat = "identity") +
  coord_flip() +
  labs(title = "Distribution of Crime Domains", x = "Crime Domain", y = "Number of Cases") +
  theme_minimal()

# Step 6: Victim Gender distribution
gender_dist <- crime_data %>%
  group_by(VictimGender) %>%
  summarise(Total = n())

ggplot(gender_dist, aes(x = VictimGender, y = Total, fill = VictimGender)) +
  geom_bar(stat = "identity") +
  geom_text(aes(label = Total), vjust = -0.5) +
  labs(title = "Gender Distribution of Victims", x = "Gender", y = "Number of Cases") +
  theme_minimal()

# Step 7: Common weapons used
weapon_used <- crime_data %>%
  group_by(WeaponUsed) %>%
  summarise(Total = n()) %>%
  arrange(desc(Total)) %>%
  head(10)

ggplot(weapon_used, aes(x = reorder(WeaponUsed, Total), y = Total, fill = WeaponUsed)) +
  geom_bar(stat = "identity") +
  coord_flip() +
  labs(title = "Top 10 Weapons Used in Crimes", x = "Weapon", y = "Count") +
  theme_minimal()

# Step 8: Crimes over time (monthly trend)
crime_data <- crime_data %>%
  mutate(Month = floor_date(DateOccurrence, "month"))

crime_trend <- crime_data %>%
  group_by(Month) %>%
  summarise(TotalCrimes = n())

crime_trend <- crime_trend %>% 
  filter(!is.na(Month))

ggplot(crime_trend, aes(x = Month, y = TotalCrimes)) +
  geom_line(linewidth = 1, color = "steelblue") +
  geom_point(color = "darkred") +
  scale_x_date(labels = date_format("%b-%Y"), date_breaks = "2 months") +
  labs(title = "Crime Trend Over Time", 
       x = "Month", 
       y = "Number of Crimes") +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1, size = 8),
    plot.margin = margin(20, 20, 20, 20)
  )

# Step 9: Save results
write_csv(crime_by_city, "outputs/citywise_crime_summary.csv")
write_csv(crime_domain, "outputs/domainwise_crime_summary.csv")

cat("EDA completed successfully.\n")
