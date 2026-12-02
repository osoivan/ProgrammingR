# ============================================================
# AIR POLLUTION ANALYSIS IN EUROPE (2023)
# Descriptive statistics, plots and hypothesis tests by country
# ============================================================


# ------------------------------------------------------------
# 1. INSTALL AND LOAD PACKAGES
# ------------------------------------------------------------
# readxl: read Excel files.
# plotly: create interactive charts.
# All calculations and static plots use base R.

if (!requireNamespace("readxl", quietly = TRUE)) {
  install.packages("readxl")
}

if (!requireNamespace("plotly", quietly = TRUE)) {
  install.packages("plotly")
}

library(readxl)


# ------------------------------------------------------------
# 2. READ THE EXCEL FILE
# Data available on https://www.eea.europa.eu/en/analysis/publications/air-quality-status-report-2025/particulate-matter-pm2.5
# ------------------------------------------------------------
# Change this path to your file location.
file_path <- "C:/data/PM25_2023.xlsx"

# Read the second sheet.
df <- as.data.frame(read_excel(file_path, sheet = 2))

# Display the original column names.
print(names(df))

required_columns <- c("Air Pollution Level", "Country1")

if (!all(required_columns %in% names(df))) {
  stop("Check the Excel sheet: the expected column names were not found.")
}

# Rename columns for easier use.
names(df)[names(df) == "Air Pollution Level"] <- "AirPollution"
names(df)[names(df) == "Country1"] <- "Country"

print(head(df))


# ------------------------------------------------------------
# 3. CHECK AND CLEAN THE DATA
# ------------------------------------------------------------
# Assumption: each row contains one monitoring station's annual
# mean PM2.5 concentration for 2023, in micrograms/m3.
# Confirm this in the spreadsheet before interpreting results.

str(df)

# Convert concentrations to numeric values.
# Non-numeric entries become NA.
df$AirPollution <- as.numeric(as.character(df$AirPollution))

# Remove spaces around country names.
df$Country <- trimws(as.character(df$Country))

# Identify valid rows.
valid_rows <- is.finite(df$AirPollution) &
  df$AirPollution >= 0 &
  !is.na(df$Country) &
  df$Country != ""

cat("\nExcluded rows:", sum(!valid_rows), "\n")

# Select valid rows and retain all columns.
df <- df[valid_rows, ]

if (nrow(df) == 0) {
  stop("No valid observations remain. Check your data.")
}

cat("Valid observations:", nrow(df), "\n")


# ------------------------------------------------------------
# 4. DESCRIPTIVE STATISTICS
# ------------------------------------------------------------
# Mean: arithmetic average.
# Median: middle value of the ordered observations.
# SD: spread of observations around their mean.
# Min and Max: lowest and highest observed values.

cat("\nOVERALL SUMMARY\n")
print(summary(df$AirPollution))

descriptive_stats <- data.frame(
  N = nrow(df),
  Mean = mean(df$AirPollution),
  Median = median(df$AirPollution),
  SD = sd(df$AirPollution),
  Min = min(df$AirPollution),
  Max = max(df$AirPollution)
)

print(descriptive_stats)

# These statistics describe the available station observations.
# They are not population-weighted exposure estimates.


# ------------------------------------------------------------
# 5. HISTOGRAM
# ------------------------------------------------------------
# Each bar counts observations within a concentration interval.
# Look for symmetry, skewness and unusually high values.

hist(
  df$AirPollution,
  breaks = 20,
  col = "steelblue",
  border = "white",
  main = "PM2.5 at European Monitoring Stations: 2023",
  xlab = "Annual PM2.5 (micrograms/m3)",
  ylab = "Number of observations"
)


# ------------------------------------------------------------
# 6. OVERALL BOXPLOT
# ------------------------------------------------------------
# Central line: median.
# Box: approximately the middle 50% of observations.
# Whiskers: extend to observations within 1.5 IQR of the box.
# Points beyond the whiskers: potential outliers.
# These points are not necessarily measurement errors.

boxplot(
  df$AirPollution,
  col = "orange",
  main = "Distribution of Annual PM2.5: 2023",
  ylab = "Annual PM2.5 (micrograms/m3)"
)


# ------------------------------------------------------------
# 7. DESCRIPTIVE STATISTICS BY COUNTRY
# ------------------------------------------------------------
# unique() identifies the different countries.
# sort() arranges their names alphabetically.

countries <- sort(unique(df$Country))

# Prepare a table to store the results.
country_stats <- data.frame(
  Country = countries,
  N = integer(length(countries)),
  Mean = rep(NA_real_, length(countries)),
  Median = rep(NA_real_, length(countries)),
  SD = rep(NA_real_, length(countries)),
  Min = rep(NA_real_, length(countries)),
  Max = rep(NA_real_, length(countries))
)

# Repeat the calculations for each country.
for (i in seq_along(countries)) {
  
  values <- df$AirPollution[df$Country == countries[i]]
  
  country_stats$N[i] <- length(values)
  country_stats$Mean[i] <- mean(values)
  country_stats$Median[i] <- median(values)
  country_stats$SD[i] <- sd(values)
  country_stats$Min[i] <- min(values)
  country_stats$Max[i] <- max(values)
}

cat("\nSTATISTICS BY COUNTRY\n")
print(country_stats, row.names = FALSE)


# ------------------------------------------------------------
# 8. DEFINE THE REFERENCE VALUES
# ------------------------------------------------------------
# Annual concentration references for this 2023 exercise.
# WHO guidance is not a legal limit.

WHO_guideline <- 5
EU_limit_2023 <- 25

# Select the reference for the hypothesis tests.
# To test against the EU 2023 reference, use:
# reference <- EU_limit_2023

reference <- WHO_guideline
alpha <- 0.05


# ------------------------------------------------------------
# 9. HYPOTHESIS TEST FOR EVERY COUNTRY
# ------------------------------------------------------------
# Question:
# Is the underlying mean represented by the sampled stations
# greater than the selected reference value?
#
# H0: mean <= reference
# H1: mean > reference
#
# Calculate the test at the null boundary: mean = reference.
#
# Standard error:
# SE = SD / sqrt(n)
#
# Test statistic:
# t = (sample mean - reference) / SE
#
# Under the null boundary and test assumptions, the one-sided
# p-value is the probability of a t-statistic at least as large
# as the observed value.
#
# The p-value is NOT the probability that H0 is true.

# Start with the country statistics already calculated.
results <- country_stats

# Add columns for the hypothesis test.
results$SE <- NA_real_
results$t_value <- NA_real_
results$Degrees_freedom <- NA_integer_
results$p_value <- NA_real_
results$Decision <- "Not tested"


for (i in seq_along(countries)) {
  
  # ---- Step 1: Select the country's observations ----
  values <- df$AirPollution[df$Country == countries[i]]
  
  n <- length(values)
  sample_mean <- mean(values)
  sample_sd <- sd(values)
  
  # At least two observations are required to estimate SD.
  if (n < 2) {
    results$Decision[i] <- "Test not performed: fewer than two observations."
    next
  }
  
  # The usual t-test is undefined when SD is zero.
  if (sample_sd == 0) {
    results$Decision[i] <- "Test not performed: zero variance."
    next
  }
  
  # ---- Step 2: Calculate the standard error ----
  # SD describes variation among observations.
  # SE describes uncertainty in the estimated mean,
  # assuming independent observations.
  standard_error <- sample_sd / sqrt(n)
  
  # ---- Step 3: Calculate the t-statistic ----
  # How many standard errors is the mean above the reference?
  t_value <- (sample_mean - reference) / standard_error
  
  # ---- Step 4: Calculate degrees of freedom ----
  degrees_freedom <- n - 1
  
  # ---- Step 5: Calculate the one-sided p-value ----
  # lower.tail = FALSE selects the right-hand tail.
  p_value <- pt(
    t_value,
    df = degrees_freedom,
    lower.tail = FALSE
  )
  
  # Store the results.
  results$SE[i] <- standard_error
  results$t_value[i] <- t_value
  results$Degrees_freedom[i] <- degrees_freedom
  results$p_value[i] <- p_value
  
  # ---- Step 6: Make the decision ----
  if (p_value < alpha) {
    
    results$Decision[i] <- paste0(
      "Null hypothesis rejected. ",
      "The mean PM2.5 concentration in 2023 is significantly higher than ",
      reference, " micrograms/m3."
    )
    
  } else {
    
    results$Decision[i] <- paste0(
      "Null hypothesis not rejected. ",
      "The test does not establish that the mean PM2.5 concentration ",
      "in 2023 is higher than ",
      reference, " micrograms/m3."
    )
    
  }
}

cat("\nINDIVIDUAL COUNTRY TESTS\n")
cat("Reference value:", reference, "micrograms/m3\n")
cat("Significance level:", alpha, "\n")

print(
  results[, c(
    "Country", "N", "Mean", "SD", "SE",
    "t_value", "Degrees_freedom", "p_value", "Decision"
  )],
  row.names = FALSE
)


# ------------------------------------------------------------
# 10. ACCOUNT FOR MULTIPLE COUNTRY TESTS
# ------------------------------------------------------------
# Testing many countries increases the chance of false positives.
# Holm adjustment accounts for these multiple comparisons.
#
# Use raw p-values to explain each individual test.
# Use Holm-adjusted results for conclusions across countries.
#
# Countries without a valid test retain their "not performed"
# explanation.

results$p_Holm <- p.adjust(results$p_value, method = "holm")
results$Decision_Holm <- results$Decision

for (i in seq_len(nrow(results))) {
  
  if (!is.na(results$p_Holm[i])) {
    
    if (results$p_Holm[i] < alpha) {
      
      results$Decision_Holm[i] <- paste0(
        "Null hypothesis rejected. ",
        "The mean PM2.5 concentration in 2023 is significantly higher than ",
        reference, " micrograms/m3."
      )
      
    } else {
      
      results$Decision_Holm[i] <- paste0(
        "Null hypothesis not rejected. ",
        "The test does not establish that the mean PM2.5 concentration ",
        "in 2023 is higher than ",
        reference, " micrograms/m3."
      )
      
    }
  }
}

cat("\nFINAL RESULTS: HOLM-ADJUSTED TESTS\n")

print(
  results[, c(
    "Country", "N", "Mean", "p_value", "p_Holm", "Decision_Holm"
  )],
  row.names = FALSE
)

# A non-significant result does not prove that the mean is below
# the reference value.
#
# Assumptions:
# - Independent observations.
# - Approximately normal data for small samples, without strong
#   outliers.
#
# Stations may be spatially correlated and are not random samples
# of national exposure. Holm adjustment does not fix these issues.
# Interpret these as classroom demonstrations, not assessments
# of national legal compliance.


# ------------------------------------------------------------
# 11. PIE CHART: HYPOTHESIS TEST OUTCOMES BY COUNTRY
# ------------------------------------------------------------
# This chart summarizes the Holm-adjusted decisions.
# It does not show legal compliance or population exposure.

results$Test_outcome <- "Test not performed"

for (i in seq_len(nrow(results))) {
  
  if (!is.na(results$p_Holm[i])) {
    
    if (results$p_Holm[i] < alpha) {
      results$Test_outcome[i] <- "Null hypothesis rejected"
    } else {
      results$Test_outcome[i] <- "Null hypothesis not rejected"
    }
    
  }
}

counts <- table(results$Test_outcome)
percentages <- 100 * as.numeric(counts) / sum(counts)

pie_labels <- paste0(
  round(percentages, 1),
  "%\n(n = ",
  as.numeric(counts),
  ")"
)

category_colours <- c(
  "Null hypothesis rejected" = "firebrick",
  "Null hypothesis not rejected" = "steelblue",
  "Test not performed" = "grey70"
)

pie_colours <- unname(category_colours[names(counts)])

print(data.frame(
  Outcome = names(counts),
  Countries = as.numeric(counts),
  Percentage = round(percentages, 1)
))

# Separate panels keep the legend from covering the pie.
layout(matrix(c(1, 2), nrow = 1), widths = c(2, 1))
old_margins <- par("mar")
par(mar = c(1, 1, 4, 1))

pie(
  counts,
  labels = pie_labels,
  col = pie_colours,
  main = paste0(
    "Country Hypothesis Tests\nReference = ",
    reference, " micrograms/m3"
  )
)

plot.new()

legend(
  "center",
  legend = names(counts),
  fill = pie_colours,
  bty = "n",
  cex = 0.8
)

layout(1)
par(mar = old_margins)


# ------------------------------------------------------------
# 12. STATIC BOXPLOTS BY COUNTRY
# ------------------------------------------------------------
# Horizontal boxplots place the first group at the bottom.
# Ascending factor levels put the highest median at the top.

country_order <- country_stats$Country[
  order(country_stats$Median)
]

df$Country <- factor(df$Country, levels = country_order)

old_margins <- par("mar")
par(mar = c(5, 11, 4, 2))

boxplot(
  AirPollution ~ Country,
  data = df,
  horizontal = TRUE,
  las = 1,
  cex.axis = 0.7,
  col = "skyblue",
  border = "black",
  xlim = range(c(df$AirPollution, WHO_guideline, EU_limit_2023)),
  main = "PM2.5 by Country: Highest Median at the Top",
  xlab = "Annual PM2.5 (micrograms/m3)",
  ylab = ""
)

abline(v = WHO_guideline, col = "firebrick", lty = 2, lwd = 2)
abline(v = EU_limit_2023, col = "darkorange3", lty = 1, lwd = 2)

legend(
  "bottomright",
  legend = c("WHO guideline: 5", "EU 2023 limit: 25"),
  col = c("firebrick", "darkorange3"),
  lty = c(2, 1),
  lwd = 2,
  cex = 0.7,
  bty = "n"
)

par(mar = old_margins)


# ------------------------------------------------------------
# 13. INTERACTIVE BOXPLOTS
# ------------------------------------------------------------
# Package::function() calls a function from a specific package.
# Pass the plot directly into layout(); no pipe is needed.

p <- plotly::plot_ly(
  data = df,
  x = ~AirPollution,
  y = ~Country,
  type = "box",
  orientation = "h",
  boxpoints = "outliers",
  marker = list(color = "steelblue"),
  showlegend = FALSE
)

p <- plotly::layout(
  p,
  title = "Annual PM2.5 by Country: 2023",
  height = max(600, 25 * length(countries)),
  margin = list(l = 160, r = 30, b = 70, t = 70),
  
  xaxis = list(
    title = "Annual PM2.5 (micrograms/m3)",
    range = c(0, max(c(df$AirPollution, EU_limit_2023)) * 1.1)
  ),
  
  yaxis = list(
    title = "",
    categoryorder = "array",
    categoryarray = country_order
  ),
  
  shapes = list(
    list(
      type = "line",
      x0 = WHO_guideline,
      x1 = WHO_guideline,
      y0 = 0,
      y1 = 1,
      xref = "x",
      yref = "paper",
      line = list(color = "firebrick", dash = "dash", width = 2)
    ),
    list(
      type = "line",
      x0 = EU_limit_2023,
      x1 = EU_limit_2023,
      y0 = 0,
      y1 = 1,
      xref = "x",
      yref = "paper",
      line = list(color = "darkorange", width = 2)
    )
  )
)

print(p)
