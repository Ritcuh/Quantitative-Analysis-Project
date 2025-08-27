# Load necessary libraries
library(dplyr)
library(ggplot2)

# Read in datasets
infections <- read.csv("infections.csv")
mitigation <- read.csv("mitigation.csv")

# Inspect column names (optional)
colnames(infections)
colnames(mitigation)

# Merge datasets on region_id
data <- left_join(infections, mitigation, by = "region_id")

# Question 1a: Nationwide infection totals by month
total_jan <- sum(data$cases_jan, na.rm = TRUE)
total_feb <- sum(data$cases_feb, na.rm = TRUE)
total_mar <- sum(data$cases_mar, na.rm = TRUE)

# Question 1b: Month-to-month growth rates
growth_jan_to_feb <- total_feb / total_jan
growth_feb_to_mar <- total_mar / total_feb

# Print answers for 1a and 1b
cat("Q1a: Nationwide infections - Jan:", total_jan, "Feb:", total_feb, "Mar:", total_mar, "\n")
cat("Q1b: Growth Jan→Feb:", round(growth_jan_to_feb, 3), "; Growth Feb→Mar:", round(growth_feb_to_mar, 3), "\n")

# Question 1c: Growth by mitigation measure
spread_by_mitigation <- data %>%
  group_by(mitigation) %>%
  summarise(
    total_feb = sum(cases_feb, na.rm = TRUE),
    total_mar = sum(cases_mar, na.rm = TRUE),
    growth_rate = total_mar / total_feb
  )

# Print answer for 1c
cat("Q1c: Growth Feb→Mar by mitigation:\n")
print(spread_by_mitigation)

# Question 2: Projected month 4 infections
month4_with_measures <- total_mar * growth_feb_to_mar
month4_without_measures <- total_mar * growth_jan_to_feb

cat("Q2a: Projected infections with continued mitigation:", round(month4_with_measures), "\n")
cat("Q2b: Projected infections if mitigation stops:", round(month4_without_measures), "\n")

# Question 2: Mechanism of Spread – Visualize growth by mitigation type
data <- data %>%
  mutate(growth = cases_mar / cases_feb)

# Create boxplot
ggplot(data, aes(x = mitigation, y = growth)) +
  geom_boxplot(fill = "steelblue") +
  labs(
    title = "Infection Growth Rate by Mitigation Measure",
    x = "Mitigation Strategy",
    y = "Growth Rate (March / February)"
  ) +
  theme_minimal()
