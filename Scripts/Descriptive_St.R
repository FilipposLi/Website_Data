###   Descriptive Statistics   ###

# Choose numeric data
numeric_data <- train_data %>%
  select(where(is.numeric))

# Descriptive Statistics of train data
descriptive_stats <- data.frame(
  Variable = names(numeric_data),
  Mean = sapply(numeric_data, mean, na.rm = TRUE),
  Median = sapply(numeric_data, median, na.rm = TRUE),
  SD = sapply(numeric_data, sd, na.rm = TRUE),
  Min = sapply(numeric_data, min, na.rm = TRUE),
  Max = sapply(numeric_data, max, na.rm = TRUE)
)

descriptive_stats[, -1] <- round(descriptive_stats[, -1], 3)
print(descriptive_stats)

# Inspect conversion rates
# Percentage of observations equal to 1
mean(train_data$conversion_rate == 1, na.rm = TRUE) * 100
# Unique values
length(unique(train_data$conversion_rate))
# Quantiles
quantile(train_data$conversion_rate,
         na.rm = TRUE)
# Distribution of values below 1
hist(
  train_data$conversion_rate[train_data$conversion_rate < 1],
  breaks = 20,
  main = "Distribution of Conversion Rate Below 1",
  xlab = "Conversion Rate",
  col = "lightblue"
)

# Test shows insufficient evidence of differences between the groups
kruskal.test(
  conversion_rate ~ traffic_source,
  data = train_data
)

# Correlation analysis
numeric_data <- train_data %>%
  select(where(is.numeric))

correlation_matrix <- cor(
  numeric_data,
  use = "complete.obs",
  method = "spearman"
)

round(correlation_matrix, 3)
# Signifance of correlation
variables <- c(
  "page_views",
  "session_duration",
  "bounce_rate",
  "time_on_page",
  "previous_visits"
)
correlation_results <- data.frame(
  Variable = variables,
  Correlation = NA,
  P_value = NA
)
for (i in seq_along(variables)) {
  
  test <- cor.test(
    train_data[[variables[i]]],
    train_data$conversion_rate,
    method = "spearman",
    exact = FALSE
  )
  
  correlation_results$Correlation[i] <- test$estimate
  correlation_results$P_value[i] <- test$p.value
}
# Correct for multiple comparisons
correlation_results$Adjusted_P_value <-
  p.adjust(correlation_results$P_value, method = "holm")

correlation_results[, -1] <-
  round(correlation_results[, -1], 4)
print(correlation_results)
