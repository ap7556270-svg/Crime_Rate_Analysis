#Statistical Analysis & Clustering

library(dplyr)
library(ggplot2)
library(readr)
library(corrplot)
library(factoextra)
library(tidyr)

# Step 1: Load cleaned data
crime_data <- read_csv("data/processed/cleaned_crime_data.csv")

# --- A. CORRELATION ANALYSIS ---------------------------------------------
# Clean up column names (remove spaces)
#crime_data <- crime_data %>%
#  rename(
#    CrimeCode = `Crime Code`,
#    CrimeDescription = `Crime Description`,
#    VictimAge = `Victim Age`,
#   VictimGender = `Victim Gender`,
#    WeaponUsed = `Weapon Used`,
#    CrimeDomain = `Crime Domain`,
#    PoliceDeployed = `Police Deployed`,
#    CaseClosed = `Case Closed`,
#    DateOccurrence = `Date of Occurrence`
#  )

# 1 Prepare numeric subset
num_data <- crime_data %>%
  select(VictimAge, PoliceDeployed) %>%
  mutate(across(everything(), as.numeric)) %>%
  drop_na()

# 2️ Compute correlation matrix
cor_matrix <- cor(num_data)

# 3️ Visualize correlations
corrplot(cor_matrix, method = "circle", type = "upper", tl.col = "black",
         tl.srt = 45, title = "Correlation Between Numeric Variables", mar = c(0,0,2,0))

# --- B. REGRESSION ANALYSIS ---------------------------------------------
  
# Goal: Predict number of police deployed based on victim age and crime domain type
# Convert CrimeDomain to factor 
crime_data$crime_domain <- as.factor(crime_data$crime_domain)

# Run linear regression
model <- lm(police_deployed ~ victim_age + crime_domain, data = crime_data)

# Show summary
summary(model)


model <- lm(police_deployed ~ victim_age + `crime_domain`, data = crime_data)
summary(model)

# Optional: visualize effect of victim age on police deployed
ggplot(crime_data, aes(x = victim_age, y = police_deployed)) +
  geom_point(alpha = 0.4) +
  geom_smooth(method = "lm", se = FALSE, color = "steelblue") +
  labs(title = "Regression: Victim Age vs Police Deployment",
       x = "Victim Age", y = "Police Deployed") +
  theme_minimal()

# --- C. CLUSTERING ANALYSIS ---------------------------------------------

# 1️ Aggregate data city-wise
city_stats <- crime_data %>%
  group_by(city) %>%
  summarise(
    AvgVictimAge = mean(victim_age, na.rm = TRUE),
    AvgPolice = mean(police_deployed, na.rm = TRUE),
    CrimeCount = n()
  ) %>%
  drop_na()

# 2️ Scale numeric features
scaled_city <- scale(city_stats[, c("AvgVictimAge", "AvgPolice", "CrimeCount")])

# 3️ Run k-means clustering
set.seed(123)
k_res <- kmeans(scaled_city, centers = 4, nstart = 25)

# 4️ Attach cluster label
city_stats$Cluster <- factor(k_res$cluster)

# 5️ Visualize clusters
fviz_cluster(k_res, data = scaled_city,
             geom = "point", ellipse.type = "convex",
             palette = "Set2", ggtheme = theme_minimal(),
             main = "City Clustering Based on Crime Patterns")

# 6️ Save outputs
dir.create("outputs", showWarnings = FALSE, recursive = TRUE)
write_csv(city_stats, "outputs/city_cluster_summary.csv")

cat("Statistical analysis & clustering completed successfully.\n")
