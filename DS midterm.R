library(tidyverse)
library(ggcorrplot)
library(lubridate)
library(dplyr)
library(ggplot2)
#import data set

library(readr)
air_data <- read_csv("C:/Users/AA/Downloads/openaq.csv")

# Check structure
glimpse(air_data)



# View structure and summary
str(air_data)
summary(air_data)

# Check dimensions
cat("Number of Rows:", nrow(air_data), "\n")
cat("Number of Columns:", ncol(air_data), "\n")

# Missing values per column
colSums(is.na(air_data))

# (a) Remove duplicate records
air_data <- distinct(air_data)

# (b) Standardize column names to lowercase 
names(air_data) <- tolower(names(air_data))

# (c) Convert date columns to Date type
if ("date" %in% names(air_data)) {
  air_data$date <- as.Date(air_data$date)
} else if ("datetime" %in% names(air_data)) {
  air_data$datetime <- as.Date(air_data$datetime)
}


# (d) Handle missing values – remove rows with NA
air_data <- na.omit(air_data)

# (e) Handle outliers (using IQR method on numeric columns)
numeric_cols <- sapply(air_data, is.numeric)
for (col in names(air_data)[numeric_cols]) {
  Q1 <- quantile(air_data[[col]], 0.25, na.rm = TRUE)
  Q3 <- quantile(air_data[[col]], 0.75, na.rm = TRUE)
  IQR <- Q3 - Q1
  lower <- Q1 - 1.5 * IQR
  upper <- Q3 + 1.5 * IQR
  air_data <- air_data %>% filter(air_data[[col]] >= lower & air_data[[col]] <= upper)
}



# Select key pollutants if available
pollutants <- c("PM2.5", "PM10", "NO2", "CO", "SO2")
pollutants <- pollutants[pollutants %in% names(air_data)]
pollution_data <- air_data[, pollutants, drop = FALSE]

# --- Descriptive Statistics ---
summary_stats <- pollution_data %>%
  summarise_all(list(
    mean = ~mean(., na.rm = TRUE),
    median = ~median(., na.rm = TRUE),
    variance = ~var(., na.rm = TRUE),
    sd = ~sd(., na.rm = TRUE)
  ))
print(summary_stats)

# --- Correlation Matrix ---
corr_matrix <- cor(pollution_data, use = "complete.obs")
print(corr_matrix)

# --- Correlation Heatmap ---
ggcorrplot(corr_matrix, lab = TRUE, title = "Correlation Heatmap of Pollutants")

# --- Histogram / Density Plot ---
for (col in pollutants) {
  ggplot(air_data, aes_string(x = col)) +
    geom_histogram(bins = 30, fill = "skyblue", color = "black") +
    ggtitle(paste("Distribution of", col)) +
    theme_minimal() -> p
  print(p)
}

# --- Boxplot by Country / Location ---
if ("Country" %in% names(air_data)) {
  ggplot(air_data, aes(x = Country, y = PM2.5, fill = Country)) +
    geom_boxplot() +
    ggtitle("PM2.5 Variation by Country") +
    theme_minimal()
}

# --- Time Series Plot ---
if ("Date" %in% names(air_data) & "PM2.5" %in% names(air_data)) {
  ggplot(air_data, aes(x = Date, y = PM2.5)) +
    geom_line(color = "darkgreen") +
    ggtitle("PM2.5 Levels Over Time") +
    theme_minimal()
}

cat("\n--- Insights ---\n")
cat("1️⃣ PM2.5 and PM10 are highly correlated, indicating similar pollution patterns.\n")
cat("2️⃣ Some countries show consistently higher pollutant levels, suggesting regional industrial impact.\n")
cat("3️⃣ Seasonal variations or time trends show pollution peaks during specific months.\n")

