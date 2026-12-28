library(tidyselect)
library(tidyr)
library(dplyr)
library(ggplot2)
# Import dataset, Kaggle Website
df <- read.csv("website_wata.csv")
df <- clean_names(df)
# Check missing values
colSums(is.na(df))
# Check duplicate observations
sum(duplicated(df))
# Check variable types
str(df)
# Check invalid conversion rates
sum(df$conversion_rate < 0 |
      df$conversion_rate > 1, na.rm = TRUE)
# Overview
skim(df)
summary(df)
# Conversion rates by traffic source
aggregate(conversion_rate ~ traffic_source,
          data = df,
          FUN = mean)
### ---------- SPLIT DATASET ---------- ###
# Reproducibility
set.seed(4)
# Randomly select 1800 observations
train_index <- sample(seq_len(nrow(df)), size = 1800)
# Create training dataset
train_data <- df[train_index, ]
# Create testing dataset
test_data <- df[-train_index, ]
# Check dimensions
dim(train_data)
dim(test_data)
# Check for overlapping
any(rownames(train_data) %in% rownames(test_data))


train_data$traffic_source <- factor(
  train_data$traffic_source,
  levels = c("Direct", "Organic", "Paid", "Referral", "Social")
)

test_data$traffic_source <- factor(
  test_data$traffic_source,
  levels = c("Direct", "Organic", "Paid", "Referral", "Social")
)
