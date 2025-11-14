#Data Import----
# Task 1: Data Import
library(readr)
library(dplyr)

# Import dataset
data <- read_csv("openaq_location_2851582_measurments.csv")

# Display structure and summary
str(data)
summary(data)

# Show dimensions
cat("Rows:", nrow(data), " Columns:", ncol(data), "\n")

# Data types of each variable
sapply(data, class)

# Missing values per column
colSums(is.na(data))

# Data Cleaning----
# 1. Remove rows with missing Parameter or Value
data_clean <- data %>%
  filter(!is.na(parameter), !is.na(value))

# 2. Remove duplicate records
data_clean <- distinct(data_clean)

# 3. Rename columns for clarity
colnames(data_clean) <- c("LocationID","LocationName","Parameter","Value","Unit",
                          "DatetimeUTC","DatetimeLocal","Timezone","Latitude","Longitude",
                          "CountryISO","IsMobile","IsMonitor","OwnerName","Provider")

# 4. Convert variables to appropriate data types
data_clean$DatetimeUTC <- as.POSIXct(data_clean$DatetimeUTC, format="%Y-%m-%dT%H:%M:%SZ", tz="UTC")
data_clean$DatetimeLocal <- as.POSIXct(data_clean$DatetimeLocal, format="%Y-%m-%dT%H:%M:%S", tz="Africa/Casablanca")
data_clean$Parameter <- as.factor(data_clean$Parameter)
data_clean$LocationName <- as.factor(data_clean$LocationName)

# 5. Add date and hour columns for analysis
data_clean <- data_clean %>%
  mutate(Date = as.Date(DatetimeLocal),
         Hour = lubridate::hour(DatetimeLocal))

# 6. Handle outliers using IQR method for Value column
Q1 <- quantile(data_clean$Value, 0.25, na.rm=TRUE)
Q3 <- quantile(data_clean$Value, 0.75, na.rm=TRUE)
IQR_val <- IQR(data_clean$Value, na.rm=TRUE)

# Keep only values within [Q1 - 1.5*IQR, Q3 + 1.5*IQR]
data_clean <- data_clean %>%
  filter(Value >= (Q1 - 1.5*IQR_val) & Value <= (Q3 + 1.5*IQR_val))

# ✅ Final Preview of Cleaned Data
cat("✅ Cleaned data is ready. Here's a preview:\n")
print(head(data_clean, 10))
#Exploratory Data Analysis (EDA)----
# Task 3: Exploratory Data Analysis
library(ggplot2)
library(tidyr)
library(ggcorrplot)

# Focus on pollutants: pm1, pm25, relativehumidity, temperature, um003
pollutants <- data_clean %>% filter(Parameter %in% c("pm1","pm25","relativehumidity","temperature","um003"))

# a) Descriptive Statistics
pollutants_stats <- pollutants %>%
  group_by(Parameter) %>%
  summarise(mean=mean(Value), median=median(Value),
            variance=var(Value), sd=sd(Value))
print(pollutants_stats)

library(dplyr)
library(tidyr)

# Step 1: Spread the data to wide format
wide_data <- pollutants %>%
  select(DatetimeUTC, Parameter, Value) %>%
  spread(key = Parameter, value = Value)

# Step 2: Select only numeric pollutant columns (excluding DatetimeUTC)
pollutant_matrix <- wide_data %>% select(-DatetimeUTC)

# Step 3: Check if at least two columns have enough non-NA values
valid_cols <- pollutant_matrix %>% select(where(~sum(!is.na(.)) > 1))

# Step 4: If valid columns exist, compute correlation
if (ncol(valid_cols) >= 2) {
  cor_matrix <- cor(valid_cols, use = "pairwise.complete.obs")
  print(cor_matrix)
} else {
  cat("❌ Not enough complete data to compute correlation.\n")
}

# b) Visual Analysis
library(ggplot2)
library(dplyr)

# Step 1: Filter valid rows (no NA in Parameter or Value)
plot_data <- pollutants %>%
  filter(!is.na(Parameter), !is.na(Value))

# Step 2: Check if there's data to plot
if (nrow(plot_data) > 0 && "Parameter" %in% colnames(plot_data)) {
  ggplot(plot_data, aes(x = Value, fill = Parameter)) +
    geom_histogram(alpha = 0.6, bins = 30, position = "identity") +
    facet_wrap(~Parameter, scales = "free") +
    theme_minimal() +
    labs(title = "Distribution of Pollutants",
         x = "Concentration",
         y = "Frequency")
} else {
  cat("❌ No valid data available for histogram plotting.\n")
}


# Boxplot across parameters
ggplot(pollutants, aes(x=Parameter, y=Value, fill=Parameter)) +
  geom_boxplot() +
  theme_minimal() +
  labs(title="Pollutant Variation")

# Time-series plot
ggplot(pollutants, aes(x=DatetimeUTC, y=Value, color=Parameter)) +
  geom_line() +
  theme_minimal() +
  labs(title="Pollutant Trends Over Time")


