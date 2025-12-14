# Load necessary libraries
library(dplyr)
library(ggplot2)
library(lubridate)
library(tidyr)
library(stringr)
library(forecast)
library(tm)
library(wordcloud)
library(scales)
library(broom)
library(randomForest)
library(xgboost)
library(caret)
library(tidyverse)
library(prophet)
library(tseries)  
library(textdata)
library(tidytext)
library(stringr)

data <- read.csv('complaints.csv')

# Parse dates using string manipulation
data <- data %>%
  mutate(
    # Split date by "/" and extract components
    month = as.numeric(sapply(strsplit(as.character(Date.received), "/"), function(x) x[1])),
    day = as.numeric(sapply(strsplit(as.character(Date.received), "/"), function(x) x[2])),
    year = as.numeric(sapply(strsplit(as.character(Date.received), "/"), function(x) x[3])),
    # Add 2000 to convert "24" to "2024" (if year is less than 100)
    year = ifelse(year < 100, year + 2000, year),
    # Create YYYY-MM format for monthly analysis
    month_year = paste0(year, "-", sprintf("%02d", month)),
    # Create quarter field (Q1, Q2, Q3, Q4)
    quarter = case_when(
      month <= 3 ~ paste0(year, "-Q1"),
      month <= 6 ~ paste0(year, "-Q2"),
      month <= 9 ~ paste0(year, "-Q3"),
      TRUE ~ paste0(year, "-Q4")
    )
  )

# Define which sub-issues are considered UDAAP-related
udaap_sub_issues <- c(
  "Card opened without my consent or knowledge",
  "Company closed your account", 
  "Credit card company isn't resolving a dispute about a purchase on your statement",
  "Overcharged for something you did purchase with the card",
  "Was not notified of investigation status or results",
  "Reporting company used your report improperly",
  "Confusing or misleading advertising about the credit card",
  "Didn't receive advertised or promotional terms",
  "Unexpected increase in interest rate",
  "Changes in terms from what was offered or advertised",
  "Card opened as result of identity theft or fraud",
  "Sent card you never applied for"
)

# Create a flag for UDAAP complaints
data$is_udaap <- data$Sub.issue %in% udaap_sub_issues

# Aggregate UDAAP complaints by month_year
monthly_udaap <- data %>%
  filter(is_udaap) %>%
  group_by(month_year) %>%
  summarize(
    complaint_count = n(),
    .groups = "drop"
  )

# Make sure month_year is ordered chronologically
monthly_udaap <- monthly_udaap %>%
  arrange(month_year)

# Create the trend graph
ggplot(monthly_udaap, aes(x = month_year, y = complaint_count, group = 1)) +
  geom_line(color = "blue", size = 1) +
  geom_point(color = "darkblue", size = 3) +
  labs(
    title = "UDAAP Complaints Trend Over Time",
    subtitle = "Monthly count of Unfair, Deceptive, or Abusive Acts or Practices complaints",
    x = "Month-Year",
    y = "Number of UDAAP Complaints"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    panel.grid.minor = element_blank(),
    panel.border = element_rect(fill = NA, color = "gray80"),
    plot.title = element_text(face = "bold"),
    plot.subtitle = element_text(color = "gray40")
  )

# If you want to add a smoothed trend line to highlight the overall pattern:
ggplot(monthly_udaap, aes(x = month_year, y = complaint_count, group = 1)) +
  geom_line(color = "blue", size = 1) +
  geom_point(color = "darkblue", size = 3) +
  geom_smooth(method = "loess", se = TRUE, color = "red", linetype = "dashed") +
  labs(
    title = "UDAAP Complaints Trend Over Time",
    subtitle = "Monthly count with smoothed trend line",
    x = "Month-Year",
    y = "Number of UDAAP Complaints"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    panel.grid.minor = element_blank(),
    panel.border = element_rect(fill = NA, color = "gray80"),
    plot.title = element_text(face = "bold"),
    plot.subtitle = element_text(color = "gray40")
  )

# 2. Investigate which banks show the steepest growth in complaints volume
# First, get monthly complaint counts for each bank
monthly_bank_complaints <- data %>%
  filter(is_udaap) %>%
  group_by(Company, month_year) %>%
  summarize(complaint_count = n(), .groups = "drop") %>%
  arrange(Company, month_year)

# Calculate growth rates for each bank over time
bank_growth_rates <- monthly_bank_complaints %>%
  group_by(Company) %>%
  arrange(month_year) %>%
  mutate(
    prev_count = lag(complaint_count),
    growth_rate = (complaint_count / prev_count - 1) * 100
  ) %>%
  ungroup()

# Get the average growth rate and total complaints for each bank
bank_metrics <- bank_growth_rates %>%
  group_by(Company) %>%
  summarize(
    avg_growth_rate = mean(growth_rate, na.rm = TRUE),
    total_complaints = sum(complaint_count),
    complaint_months = n_distinct(month_year[complaint_count > 0]),
    .groups = "drop"
  ) %>%
  # Only consider banks with sufficient data and >1000 total complaints
  filter(total_complaints > 1000 & complaint_months >= 2) %>%
  # Order by growth rate to find highest growth banks
  arrange(desc(avg_growth_rate))

# Get the top 5 banks
top_5_banks <- head(bank_metrics, 5)$Company

# Print the selected top 5 banks with their metrics
top_bank_summary <- bank_metrics %>%
  filter(Company %in% top_5_banks) %>%
  select(Company, avg_growth_rate, total_complaints) %>%
  mutate(avg_growth_rate = round(avg_growth_rate, 2)) %>%
  arrange(desc(avg_growth_rate))

print("Top 5 Banks with >1000 Complaints and Highest Growth Rate:")
print(top_bank_summary)

# Filter data for only the top 5 banks
top_banks_data <- monthly_bank_complaints %>%
  filter(Company %in% top_5_banks)

# Fill in missing month-year combinations with zeros for complete time series
all_months <- unique(monthly_bank_complaints$month_year)
all_companies <- top_5_banks

# Create complete grid of all months and top 5 companies
complete_grid <- expand.grid(
  month_year = all_months,
  Company = all_companies,
  stringsAsFactors = FALSE
)

# Join with actual data and fill missing values with zeros
top_banks_complete <- complete_grid %>%
  left_join(top_banks_data, by = c("month_year", "Company")) %>%
  mutate(complaint_count = ifelse(is.na(complaint_count), 0, complaint_count))

# Make sure month_year is correctly ordered
top_banks_complete <- top_banks_complete %>%
  arrange(month_year)

# Create a data frame with bank information for the legend
bank_legend_info <- bank_metrics %>%
  filter(Company %in% top_5_banks) %>%
  mutate(
    legend_label = paste0(Company, " (Total: ", total_complaints, 
                          ", Growth: ", round(avg_growth_rate, 1), "%)")
  )

# Join to get the legend labels
top_banks_complete <- top_banks_complete %>%
  left_join(bank_legend_info %>% select(Company, legend_label), by = "Company") %>%
  mutate(legend_label = factor(legend_label, levels = bank_legend_info$legend_label))

# First, convert your month_year column to a proper Date object
# Assuming your dataframe is called "top_banks_complete"
top_banks_complete$month_year <- as.Date(paste0(top_banks_complete$month_year, "-01"))

# Now create your plot with the proper Date format
complaints_trend_plot <- ggplot(top_banks_complete, aes(x = month_year, y = complaint_count, 
                                                        color = legend_label, group = legend_label)) +
  geom_line(size = 1) +
  geom_point(size = 2) +
  theme_minimal() +
  labs(
    title = "Complaint Volume Trends for Top 5 Banks with Highest Growth Rates",
    subtitle = "Banks with >1000 total complaints",
    x = "Month",
    y = "Number of Complaints",
    color = "Bank"
  ) +
  theme(
    legend.position = "bottom",
    legend.title = element_blank(),
    axis.text.x = element_text(angle = 45, hjust = 1),
    plot.title = element_text(face = "bold"),
    panel.grid.minor = element_blank()
  ) +
  scale_x_date(date_breaks = "2 month", date_labels = "%b %Y") +
  scale_y_continuous(labels = comma) +
  geom_smooth(method = "loess", se = FALSE, linetype = "dashed", alpha = 0.5)

# Display the plot
print(complaints_trend_plot)

# First, convert month_year to proper Date format
# Assuming your dataframe is called top_banks_complete
top_banks_complete$date <- as.Date(paste0(top_banks_complete$month_year, "-01"))

# Organize data by bank and date
ts_data <- top_banks_complete %>%
  arrange(legend_label, date)

# Function to calculate growth metrics for each bank
analyze_bank_growth <- function(data) {
  # Split data by bank
  banks <- unique(data$legend_label)
  results <- data.frame()
  
  for (bank in banks) {
    bank_data <- data %>% 
      filter(legend_label == bank) %>%
      arrange(date)
    
    # Skip if insufficient data
    if(nrow(bank_data) < 4) next
    
    # Convert to time series object
    ts_complaints <- ts(bank_data$complaint_count, 
                        frequency = 12,
                        start = c(year(min(bank_data$date)), month(min(bank_data$date))))
    
    # Linear trend model
    time_idx <- 1:length(ts_complaints)
    linear_model <- lm(ts_complaints ~ time_idx)
    
    # Calculate average monthly growth rate
    avg_monthly_growth_abs <- coef(linear_model)[2] # Absolute monthly increase
    avg_monthly_growth_pct <- mean((bank_data$complaint_count[-1] / bank_data$complaint_count[-nrow(bank_data)]) - 1, na.rm = TRUE) * 100
    
    # Calculate compound annual growth rate (if data spans different years)
    first_value <- bank_data$complaint_count[1]
    last_value <- bank_data$complaint_count[nrow(bank_data)]
    time_span_years <- as.numeric(diff(range(bank_data$date)))/365.25
    
    cagr <- (((last_value/first_value)^(1/time_span_years)) - 1) * 100
    
    # ARIMA model for more sophisticated forecasting
    arima_model <- auto.arima(ts_complaints)
    
    # Add results to dataframe
    results <- rbind(results, data.frame(
      bank = bank,
      avg_monthly_growth_absolute = avg_monthly_growth_abs,
      avg_monthly_growth_percent = avg_monthly_growth_pct,
      compound_annual_growth_rate = cagr,
      first_period_complaints = first_value,
      last_period_complaints = last_value,
      time_span_years = time_span_years,
      linear_trend_p_value = summary(linear_model)$coefficients[2,4],
      linear_trend_r_squared = summary(linear_model)$r.squared,
      arima_model_order = paste(arima_model$arma[c(1,6,2)], collapse=",")
    ))
  }
  
  # Sort by growth rate
  results <- results %>% arrange(desc(avg_monthly_growth_percent))
  return(results)
}

# Run the analysis
growth_analysis <- analyze_bank_growth(top_banks_complete)

# Print results
print(growth_analysis)

#### Task 3 ######

# Ensure monthly_udaap has proper date format
monthly_udaap <- monthly_udaap %>%
  mutate(date = as.Date(paste0(month_year, "-01")))

# ======== APPROACH 2: Prophet Model ========
# Prepare data for Prophet
prophet_data <- data.frame(
  ds = monthly_udaap$date,
  y = monthly_udaap$complaint_count
)

# Fit Prophet model
prophet_model <- prophet(prophet_data, 
                         yearly.seasonality = TRUE,
                         weekly.seasonality = FALSE,
                         daily.seasonality = FALSE)

# Create future dataframe for prediction
future <- make_future_dataframe(prophet_model, periods = 12, freq = "month")

# Make predictions
prophet_forecast <- predict(prophet_model, future)

prophet_forecast<-prophet_forecast[-26,]

# Plot Prophet forecast
plot(prophet_model, prophet_forecast, 
     main = "UDAAP Complaints Forecast (Prophet)")


# Convert monthly_udaap data to quarterly for correlation
monthly_udaap <- monthly_udaap %>%
  mutate(date = as.Date(paste0(month_year, "-01")),
         year = year(date),
         month = month(date),
         quarter = case_when(
           month <= 3 ~ paste0(year, " Q1"),
           month <= 6 ~ paste0(year, " Q2"),
           month <= 9 ~ paste0(year, " Q3"),
           TRUE ~ paste0(year, " Q4")
         ))

# Aggregate complaints by quarter
quarterly_udaap <- monthly_udaap %>%
  group_by(quarter) %>%
  summarize(complaint_count = sum(complaint_count), .groups = "drop")

# Create a dataframe for the economic indicators from the CSV
economic_data <- data.frame(
  quarter = c("2023 Q1", "2023 Q2", "2023 Q3", "2023 Q4", 
              "2024 Q1", "2024 Q2", "2024 Q3", "2024 Q4"),
  unemployment_rate = c(5.6, 6.8, 8.1, 9.2, 9.7, 9.9, 10.0, 9.5),
  inflation_rate = c(2.3, 1.5, 1.3, 1.3, 1.4, 1.4, 1.4, 1.5)
)

# Merge the complaints data with economic indicators
complaints_econ_data <- quarterly_udaap %>%
  inner_join(economic_data, by = "quarter")

# Calculate correlations
unemployment_correlation <- cor(complaints_econ_data$complaint_count, 
                                complaints_econ_data$unemployment_rate)
inflation_correlation <- cor(complaints_econ_data$complaint_count, 
                             complaints_econ_data$inflation_rate)

# Print the correlations
cat("Correlation between UDAAP complaints and unemployment rate:", 
    round(unemployment_correlation, 3), "\n")
cat("Correlation between UDAAP complaints and inflation rate:", 
    round(inflation_correlation, 3), "\n")

# Task 4

# Analysis of most frequent UDAAP sub-issues by bank
# First, get counts of each UDAAP sub-issue by company
udaap_subissue_by_bank <- data %>%
  filter(is_udaap) %>%
  group_by(Company, Sub.issue) %>%
  summarize(issue_count = n(), .groups = "drop") %>%
  arrange(Company, desc(issue_count))

# Get the top UDAAP sub-issue for each bank
top_udaap_issue_by_bank <- udaap_subissue_by_bank %>%
  group_by(Company) %>%
  slice_max(order_by = issue_count, n = 1) %>%
  ungroup() %>%
  arrange(desc(issue_count))

# Print the top UDAAP issue for each bank
print("Most Frequent UDAAP Sub-Issue by Bank:")
print(top_udaap_issue_by_bank)

# Focus on banks with significant complaint volumes (e.g., >500 total UDAAP complaints)
major_banks_udaap <- udaap_subissue_by_bank %>%
  group_by(Company) %>%
  mutate(total_company_udaap = sum(issue_count)) %>%
  ungroup() %>%
  filter(total_company_udaap > 500) %>%
  arrange(Company, desc(issue_count))

# Get top 3 issues for major banks
top3_issues_major_banks <- major_banks_udaap %>%
  group_by(Company) %>%
  slice_max(order_by = issue_count, n = 3) %>%
  mutate(
    percent_of_company_udaap = issue_count / total_company_udaap * 100,
    rank = row_number()
  ) %>%
  ungroup() %>%
  arrange(Company, rank)

# Print the top 3 UDAAP issues for major banks
print("Top 3 UDAAP Sub-Issues for Major Banks (>500 total UDAAP complaints):")
print(top3_issues_major_banks %>% 
        select(Company, total_company_udaap, Sub.issue, issue_count, percent_of_company_udaap) %>%
        mutate(percent_of_company_udaap = round(percent_of_company_udaap, 1)))

# Create a visualization of top issues for the largest banks
# Get the top 5 banks by total UDAAP complaint volume
top5_banks_by_volume <- major_banks_udaap %>%
  select(Company, total_company_udaap) %>%
  distinct() %>%
  arrange(desc(total_company_udaap)) %>%
  slice_head(n = 5) %>%
  pull(Company)

# Filter data for top 5 banks and their top 3 issues
top5_banks_top3_issues <- top3_issues_major_banks %>%
  filter(Company %in% top5_banks_by_volume)

# Create plot of top 3 issues for top 5 banks
top_issues_plot <- ggplot(top5_banks_top3_issues, 
                          aes(x = reorder(Company, -total_company_udaap), 
                              y = issue_count, 
                              fill = Sub.issue)) +
  geom_col(position = "dodge") +
  coord_flip() +
  theme_minimal() +
  labs(
    title = "Top 3 UDAAP Sub-Issues for Top 5 Banks by Complaint Volume",
    x = "Bank",
    y = "Number of Complaints",
    fill = "Sub-Issue"
  ) +
  theme(
    legend.position = "bottom",
    plot.title = element_text(face = "bold"),
    axis.text.y = element_text(face = "bold")
  ) +
  guides(fill = guide_legend(ncol = 1))

# Display the plot
print(top_issues_plot)

# Compare UDAAP issue distribution across all banks
# Calculate the overall distribution of UDAAP sub-issues
overall_udaap_distribution <- data %>%
  filter(is_udaap) %>%
  group_by(Sub.issue) %>%
  summarize(
    total_issue_count = n(),
    .groups = "drop"
  ) %>%
  mutate(
    percent_of_all_udaap = total_issue_count / sum(total_issue_count) * 100
  ) %>%
  arrange(desc(total_issue_count))

# Print overall UDAAP issue distribution
print("Overall Distribution of UDAAP Sub-Issues:")
print(overall_udaap_distribution %>%
        mutate(percent_of_all_udaap = round(percent_of_all_udaap, 1)))

# Create heatmap of UDAAP issues by bank
# For this, let's focus on top banks and top issues
top_banks <- major_banks_udaap %>%
  select(Company, total_company_udaap) %>%
  distinct() %>%
  arrange(desc(total_company_udaap)) %>%
  slice_head(n = 10) %>%
  pull(Company)

top_issues <- overall_udaap_distribution %>%
  slice_head(n = 6) %>%
  pull(Sub.issue)

# Create data for heatmap
heatmap_data <- udaap_subissue_by_bank %>%
  filter(Company %in% top_banks & Sub.issue %in% top_issues) %>%
  group_by(Company) %>%
  mutate(percent_of_company = issue_count / sum(issue_count) * 100) %>%
  ungroup()

# Create the heatmap
heatmap_plot <- ggplot(heatmap_data, aes(x = reorder(Company, -issue_count), 
                                         y = Sub.issue, 
                                         fill = percent_of_company)) +
  geom_tile(color = "white") +
  scale_fill_gradient(low = "lightblue", high = "darkblue", name = "% of Bank's UDAAP") +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1, face = "bold"),
    plot.title = element_text(face = "bold"),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank()
  ) +
  labs(
    title = "UDAAP Sub-Issue Distribution Across Top 10 Banks",
    x = "Bank",
    y = "Sub-Issue"
  ) +
  geom_text(aes(label = sprintf("%.1f%%", percent_of_company)), 
            color = "white", size = 3)


# Overall UDAAP sub-issue analysis (not segregated by bank)
overall_udaap_issues <- data %>%
  filter(is_udaap) %>%
  group_by(Sub.issue) %>%
  summarize(
    issue_count = n(),
    .groups = "drop"
  ) %>%
  arrange(desc(issue_count)) %>%
  mutate(
    percentage = issue_count / sum(issue_count) * 100,
    percentage = round(percentage, 1)
  )

# Print the top UDAAP issues overall
print("Top UDAAP Sub-Issues Overall (Across All Banks):")
print(overall_udaap_issues)

# Create a visual representation of the top UDAAP issues
# Limit to top 10 for better visualization
top10_udaap_issues <- overall_udaap_issues %>%
  slice_head(n = 10)


# Time series analysis of top 3 UDAAP issues
top3_issues <- overall_udaap_issues %>%
  slice_head(n = 3) %>%
  pull(Sub.issue)

# Get monthly counts for top 3 issues
monthly_top3_issues <- data %>%
  filter(is_udaap & Sub.issue %in% top3_issues) %>%
  group_by(month_year, Sub.issue) %>%
  summarize(
    issue_count = n(),
    .groups = "drop"
  ) %>%
  arrange(month_year)

# Convert month_year to Date format for proper plotting
monthly_top3_issues <- monthly_top3_issues %>%
  mutate(date = as.Date(paste0(month_year, "-01")))

# Create time series plot for top 3 issues
timeseries_plot <- ggplot(monthly_top3_issues, 
                          aes(x = date, 
                              y = issue_count, 
                              color = Sub.issue,
                              group = Sub.issue)) +
  geom_line(size = 1) +
  geom_point(size = 2) +
  theme_minimal() +
  labs(
    title = "Monthly Trend of Top 3 UDAAP Sub-Issues",
    x = "Month",
    y = "Number of Complaints",
    color = "Sub-Issue"
  ) +
  theme(
    legend.position = "bottom",
    axis.text.x = element_text(angle = 45, hjust = 1),
    plot.title = element_text(face = "bold")
  ) +
  scale_x_date(date_breaks = "2 month", date_labels = "%b %Y") +
  scale_y_continuous(labels = comma)

### Task 5 ####

# Analysis of complaints with delay in resolution across major US banks
# Filter for specified banks and delayed responses

# Define the major banks we want to analyze
major_banks <- c("JPMORGAN CHASE & CO.", "DISCOVER BANK", "AMERICAN EXPRESS COMPANY", "CAPITAL ONE FINANCIAL CORPORATION", 
                 "BANK OF AMERICA, NATIONAL ASSOCIATION", "WELLS FARGO & COMPANY", "CITIBANK, N.A.", "U.S. BANCORP", "PNC Bank N.A.")

# Get complaints with delayed resolution (where Timely.response is not "Yes")
delayed_resolution_complaints <- data %>%
  filter(
 
    Timely.response. != "Yes"
  ) %>%
  mutate(
    is_udaap = Sub.issue %in% udaap_sub_issues  # Keep the UDAAP flag
  )

# Count the number of delayed responses by Sub-issue
sub_issue_delays <- delayed_resolution_complaints %>%
  group_by(Sub.issue) %>%
  summarize(count = n()) %>%
  arrange(desc(count))

# View the top Sub-issues with most delayed responses
head(sub_issue_delays, 10)

# Get top 10 Sub-issues
top_10_delayed <- head(sub_issue_delays, 10)
top_10_delayed <-top_10_delayed[-3,]

# Create the plot
ggplot(top_10_delayed, aes(x = reorder(Sub.issue, count), y = count)) +
  geom_bar(stat = "identity", fill = "darkred") +
  coord_flip() +
  labs(
    title = "Top 10 Sub-issues with Delayed Resolution",
    subtitle = "Analysis across major banks",
    x = "Sub-issue",
    y = "Number of Delayed Resolutions"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold"),
    axis.text.y = element_text(size = 9)
  )


### Additional ###

# Read the data
data <- read.csv("boa.csv", stringsAsFactors = FALSE)

# Parse dates using string manipulation as requested
data <- data %>%
  mutate(
    # Split date by "/" and extract components
    month = as.numeric(sapply(strsplit(as.character(Date.received), "/"), function(x) x[1])),
    day = as.numeric(sapply(strsplit(as.character(Date.received), "/"), function(x) x[2])),
    year = as.numeric(sapply(strsplit(as.character(Date.received), "/"), function(x) x[3])),
    # Add 2000 to convert "24" to "2024" (if year is less than 100)
    year = ifelse(year < 100, year + 2000, year),
    # Create YYYY-MM format for monthly analysis
    month_year = paste0(year, "-", sprintf("%02d", month)),
    # Create quarter field (Q1, Q2, Q3, Q4)
    quarter = case_when(
      month <= 3 ~ paste0(year, "-Q1"),
      month <= 6 ~ paste0(year, "-Q2"),
      month <= 9 ~ paste0(year, "-Q3"),
      TRUE ~ paste0(year, "-Q4")
    )
  )


# Filter for rows with the target sub-issues
filtered_data <- data %>%
  filter(Sub.issue %in% target_sub_issues)

# Count complaints by month and sub-issue
monthly_counts <- filtered_data %>%
  group_by(month_year, Sub.issue) %>%
  summarise(complaint_count = n(), .groups = "drop") %>%
  arrange(month_year)

# Count total complaints by month (regardless of sub-issue)
monthly_totals <- filtered_data %>%
  group_by(month_year) %>%
  summarise(complaint_count = n(), .groups = "drop") %>%
  arrange(month_year)

# Create a visual graph of the monthly total trends
ggplot(monthly_totals, aes(x = month_year, y = complaint_count)) +
  geom_line(color = "#1F77B4", linewidth = 1.5, group = 1) +
  geom_point(color = "#1F77B4", size = 4) +
  theme_minimal() +
  labs(
    title = "Total Monthly Bank of America Complaints",
    subtitle = "For Selected Sub-Issues",
    x = "Month",
    y = "Number of Complaints"
  ) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    plot.title = element_text(hjust = 0.5, face = "bold"),
    plot.subtitle = element_text(hjust = 0.5)
  ) +
  scale_y_continuous(breaks = function(x) seq(0, max(x), by = 10))

## Sentiment ###


# Read the data
data <- read.csv('complaints.csv')

# Parse dates using string manipulation
data <- data %>%
  mutate(
    # Split date by "/" and extract components
    month = as.numeric(sapply(strsplit(as.character(Date.received), "/"), function(x) x[1])),
    day = as.numeric(sapply(strsplit(as.character(Date.received), "/"), function(x) x[2])),
    year = as.numeric(sapply(strsplit(as.character(Date.received), "/"), function(x) x[3])),
    # Add 2000 to convert "24" to "2024" (if year is less than 100)
    year = ifelse(year < 100, year + 2000, year),
    # Create YYYY-MM format for monthly analysis
    month_year = paste0(year, "-", sprintf("%02d", month)),
    # Create quarter field (Q1, Q2, Q3, Q4)
    quarter = case_when(
      month <= 3 ~ paste0(year, "-Q1"),
      month <= 6 ~ paste0(year, "-Q2"),
      month <= 9 ~ paste0(year, "-Q3"),
      TRUE ~ paste0(year, "-Q4")
    )
  )

# Define which sub-issues are considered UDAAP-related
udaap_sub_issues <- c(
  "Card opened without my consent or knowledge",
  "Company closed your account", 
  "Credit card company isn't resolving a dispute about a purchase on your statement",
  "Overcharged for something you did purchase with the card",
  "Was not notified of investigation status or results",
  "Reporting company used your report improperly",
  "Confusing or misleading advertising about the credit card",
  "Didn't receive advertised or promotional terms",
  "Unexpected increase in interest rate",
  "Changes in terms from what was offered or advertised",
  "Card opened as result of identity theft or fraud",
  "Sent card you never applied for"
)

# Create a flag for UDAAP complaints
data$is_udaap <- data$Sub.issue %in% udaap_sub_issues

# Convert Timely.response. to binary (0/1)
data <- data %>%
  mutate(Timely.response.binary = ifelse(Timely.response. == "Yes", 1, 0))

# Filter for UDAAP complaints with narratives
udaap_with_narratives <- data %>%
  filter(is_udaap & !is.na(Consumer.complaint.narrative) & Consumer.complaint.narrative != "")

# Print the count of complaints with narratives
cat("Number of UDAAP complaints with narratives:", nrow(udaap_with_narratives), "\n")

# Use the built-in 'bing' lexicon from tidytext (no download needed)
bing_lexicon <- get_sentiments("bing")

# Tokenize the narratives and analyze sentiment
complaint_words <- udaap_with_narratives %>%
  select(Complaint.ID, Consumer.complaint.narrative, Timely.response.binary, Sub.issue) %>%
  unnest_tokens(word, Consumer.complaint.narrative) %>%
  anti_join(stop_words, by = "word") %>%
  inner_join(bing_lexicon, by = "word")

# Calculate sentiment score per complaint
# Convert sentiment to numeric: positive = 1, negative = -1
complaint_words <- complaint_words %>%
  mutate(sentiment_value = ifelse(sentiment == "positive", 1, -1))

complaint_sentiment <- complaint_words %>%
  group_by(Complaint.ID, Timely.response.binary, Sub.issue) %>%
  summarize(
    sentiment_score = sum(sentiment_value),
    word_count = n(),
    positive_words = sum(sentiment_value == 1),
    negative_words = sum(sentiment_value == -1),
    sentiment_ratio = positive_words / (negative_words + 0.001), # Add small value to avoid division by zero
    .groups = "drop"
  )

# Add sentiment categories
complaint_sentiment <- complaint_sentiment %>%
  mutate(sentiment_category = case_when(
    sentiment_score < 0 ~ "Negative",
    sentiment_score > 0 ~ "Positive",
    TRUE ~ "Neutral"
  ))

# Print summary of sentiment scores
cat("\nSummary of sentiment scores:\n")
print(summary(complaint_sentiment$sentiment_score))

# Print count by sentiment category
sentiment_counts <- complaint_sentiment %>%
  group_by(sentiment_category) %>%
  summarize(count = n(), .groups = "drop")

cat("\nCounts by sentiment category:\n")
print(sentiment_counts)

# Calculate correlation between sentiment score and timely response
correlation <- cor.test(complaint_sentiment$sentiment_score, complaint_sentiment$Timely.response.binary)

cat("\nCorrelation between sentiment score and timely response:\n")
cat("Correlation coefficient:", round(correlation$estimate, 3), "\n")
cat("p-value:", round(correlation$p.value, 4), "\n")

# Create contingency table for sentiment category vs timely response
contingency_table <- table(complaint_sentiment$sentiment_category, 
                           ifelse(complaint_sentiment$Timely.response.binary == 1, "Timely", "Not Timely"))

cat("\nContingency table of sentiment category vs timely response:\n")
print(contingency_table)

# Chi-square test for association between sentiment category and timely response
chi_square_test <- chisq.test(contingency_table)

cat("\nChi-square test for association between sentiment category and timely response:\n")
print(chi_square_test)

# Calculate response rates by sentiment category
response_rates <- complaint_sentiment %>%
  group_by(sentiment_category) %>%
  summarize(
    total = n(),
    timely_responses = sum(Timely.response.binary),
    timely_rate = timely_responses / total,
    .groups = "drop"
  )

cat("\nTimely response rates by sentiment category:\n")
print(response_rates)

# Visualize the relationship between sentiment and timely response
# Plot 1: Distribution of sentiment scores by timely response
ggplot(complaint_sentiment, aes(x = sentiment_score, fill = factor(Timely.response.binary))) +
  geom_density(alpha = 0.6) +
  scale_fill_manual(values = c("#E74C3C", "#2ECC71"), 
                    labels = c("Not Timely", "Timely"),
                    name = "Response") +
  labs(
    title = "Distribution of Sentiment Scores by Response Timeliness",
    subtitle = "UDAAP Complaints with Narratives",
    x = "Sentiment Score (Negative to Positive)",
    y = "Density"
  ) +
  theme_minimal()


# Combine timeliness and sentiment by sub-issue
timeliness_sentiment_by_subissue <- complaint_sentiment %>%
  group_by(Sub.issue) %>%
  summarize(
    timely_rate = mean(Timely.response.binary),
    avg_sentiment = mean(sentiment_score),
    n_complaints = n(),
    .groups = "drop"
  ) %>%
  arrange(timely_rate)

# Plot 5: Timeliness vs sentiment by sub-issue
ggplot(timeliness_sentiment_by_subissue, 
       aes(x = avg_sentiment, y = timely_rate, size = n_complaints, color = Sub.issue)) +
  geom_point(alpha = 0.7) +
  labs(
    title = "Timeliness vs Sentiment by UDAAP Sub-issue",
    subtitle = "Size indicates number of complaints",
    x = "Average Sentiment Score",
    y = "Timely Response Rate"
  ) +
  theme_minimal() +
  scale_y_continuous(labels = percent) +
  geom_hline(yintercept = mean(timeliness_sentiment_by_subissue$timely_rate), 
             linetype = "dashed", color = "gray50") +
  geom_vline(xintercept = 0, linetype = "dashed", color = "gray50") +
  theme(legend.position = "bottom")

