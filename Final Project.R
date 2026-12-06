############# Final Project ###############
setwd("~/Dropbox/My Mac (Apple’s MacBook Air)/Desktop/Purdue/Fall 2026/PS Methodology/Final project/Final dataset/GDP growth")

## Load Military Involvement in Economy dataset 
library(readxl)
# include na: Import "NA" as missing values
military_economy <- read_excel("~/Dropbox/My Mac (Apple’s MacBook Air)/Desktop/Purdue/Fall 2026/PS Methodology/Final project/Final dataset/M3-Dataset-V1.xlsx", na = c("", "NA"))

# the number of missing observations in each variable
colSums(is.na(military_economy))
View(military_economy)
summary(military_economy$mil_eco_own)

# remove unnecessary columns
library(dplyr)
military_economy <- military_economy %>%
  select(country_iso3c, countryname_standard, year, mil_eco_own_std) %>%
  rename(
    country_code = country_iso3c,
    country = countryname_standard
  )
View(military_economy)

## Load World Bank dataset provided by the instructor on gdp_pc
library(haven)
gdppc.wb <- read_dta("~/Dropbox/My Mac (Apple’s MacBook Air)/Desktop/Purdue/Fall 2026/PS Methodology/Final project/Final dataset/world_bank.dta")
View(gdppc.wb)

## Load World Bank dataset on investment in public education
investment.wb <- read.csv("~/Dropbox/My Mac (Apple’s MacBook Air)/Desktop/Purdue/Fall 2026/PS Methodology/Final project/Final dataset/Public investment in edu/API_SE.PRM.CMPT.FE.ZS_DS2_en_csv_v2_74937.csv",
                          skip = 4,
                          header = TRUE)
View(investment.wb)

## Load World Bank dataset on productivity
library(readxl)
productivity.wb <- read_excel("~/Dropbox/My Mac (Apple’s MacBook Air)/Desktop/Purdue/Fall 2026/PS Methodology/Final project/Final dataset/Productivity/GlobalProductivityAggregateDatabase.xlsx", sheet = "dtfp")
View(productivity.wb)

## Load World Bank dataset on gdp growth
gdp.growth <- read.csv("~/Dropbox/My Mac (Apple’s MacBook Air)/Desktop/Purdue/Fall 2026/PS Methodology/Final project/Final dataset/GDP growth/API_NY.GDP.MKTP.KD.ZG_DS2_en_csv_v2_60678.csv", 
                       skip = 4,
                       header = TRUE)
View(gdp.growth)

#### Merge 3 datasets together for DV measures
library(dplyr)
library(tidyr)

## Reshape productivity dataset for long format
productivity_long <- productivity.wb %>%
  select(country, countrycode, matches("^X?\\d{4}$")) %>%
  pivot_longer(
    cols = matches("^X?\\d{4}$"),
    names_to = "year",
    names_pattern = "X?(\\d{4})",
    values_to = "total factor productivity"
  ) %>%
  mutate(year = as.integer(year)) %>%
  rename(country_code = countrycode)
# check the result 
head(productivity_long)
tail(productivity_long)
View(productivity_long)

## Reshape investment dataset for long format
investment_long <- investment.wb %>%
  select(Country.Name, Country.Code, matches("^X?\\d{4}$")) %>%
  pivot_longer(
    cols = matches("^X?\\d{4}$"),
    names_to = "year",
    names_pattern = "X?(\\d{4})",
    values_to = "primary completion rate"
  ) %>%
  mutate(year = as.integer(year)) %>%
  rename(
    country = Country.Name,
    country_code = Country.Code
    )
# check the result 
head(investment_long)
tail(investment_long)
View(investment_long)

## Reshape GDP PC dataset, only keep necessary columns
gdppc_long <- gdppc.wb %>%
  select(country, year, gdp_pc) %>%
  mutate(year = as.integer(year)) 

# check the result 
head(gdppc_long)
tail(gdppc_long)
View(gdppc_long)

## Reshape productivity dataset for GDP growth
gdp_growth_long <- gdp.growth %>%
  select(Country.Name, Country.Code, matches("^X?\\d{4}$")) %>%
  pivot_longer(
    cols = matches("^X?\\d{4}$"),
    names_to = "year",
    names_pattern = "X?(\\d{4})",
    values_to = "gdp growth"
  ) %>%
  mutate(year = as.integer(year)) %>%
  rename(
    country = Country.Name,
    country_code = Country.Code
  )

# Rename vars before merging
productivity_long <- productivity_long %>%
  rename(total_factor_productivity = `total factor productivity`)

investment_long <- investment_long %>%
  rename(primary_completion_rate = `primary completion rate`)

gdp_growth_long <- gdp_growth_long %>%
  rename(gdp_growth = `gdp growth`)

# Standardize country codes and years
productivity_long <- productivity_long %>%
  mutate(country_code = as.character(country_code),
         year = as.integer(year))

investment_long <- investment_long %>%
  mutate(country_code = as.character(country_code),
         year = as.integer(year))

gdp_growth_long <- gdp_growth_long %>%
  mutate(country_code = as.character(country_code),
         year = as.integer(year))

gdp_pc_long <- gdppc.wb %>%
  mutate(country = as.character(country),
         year = as.integer(year))

military_economy <- military_economy %>%
  mutate(country_code = as.character(country_code),
         year = as.integer(year))

# Merge 5 datasets together
final_data <- productivity_long %>%
  full_join(
    investment_long %>%
      select(country_code, year, primary_completion_rate),
    by = c("country_code", "year")
  ) %>%
  full_join(
    gdp_growth_long %>%
      select(country_code, year, gdp_growth),
    by = c("country_code", "year")
  ) %>%
  full_join(
    gdp_pc_long %>%
      select(country, year, gdp_pc),
    by = c("country", "year")
  ) %>%
  full_join(
    military_economy %>%
      select(country_code, year, mil_eco_own_std),
    by = c("country_code", "year")
  ) %>%
  arrange(country_code, year)

# Save my final dataset
write.csv(
  final_data,
  "final_country_year_panel.csv",
  row.names = FALSE
)

####### Load final dataset
merge_data <- read.csv("~/Dropbox/My Mac (Apple’s MacBook Air)/Desktop/Purdue/Fall 2026/PS Methodology/Final project/Final dataset/final_country_year_panel.csv")
View(merge_data)  # consider to cut down non-overlapping years
dim(merge_data) # 23,459 observations

## Calculate missing data for each variable
missing_summary <- data.frame(
  variable = names(merge_data),
  total_obs = nrow(merge_data),
  missing_n = sapply(merge_data, function(x) sum(is.na(x))),
  missing_prop = sapply(merge_data, function(x) mean(is.na(x))),
  missing_pct = sapply(merge_data, function(x) mean(is.na(x)) * 100)
)

# Sort by highest proportion of missing data
missing_summary <- missing_summary[
  order(-missing_summary$missing_prop), 
]

# View results
print(missing_summary)

# keep all observations from 1980-2018 for regression models later
library(dplyr)
revised_data <- merge_data %>%
  filter(year >= 1990 & year <= 2018)
View(revised_data)
dim(revised_data)

# check the distribution of military economy
summary(revised_data$mil_eco_own_std) # a bit right-skewed
# to decide whether need to log, check its distribution
hist(revised_data$mil_eco_own_std, freq = FALSE,
     xlab = "The proportion of military-owned enterprises",
     col = "plum2",
     main = "Distribution of military-owned enterprises")
# the distribution is right-skewed with a few outliers, need to log

# Create log-transformed and lagged military economic ownership
library(dplyr)
revised_data <- revised_data %>%
  arrange(country_code, year) %>%
  group_by(country_code) %>%
  mutate(
    mil_eco_own_log = log1p(mil_eco_own_std),
    mil_eco_own_log_lag1 = lag(mil_eco_own_log, 1)
  ) %>%
  ungroup()

# check the histogram of the lagged log of military economic ownership (t-1)
hist(revised_data$mil_eco_own_log_lag1, freq = FALSE,
     xlab = "Logged and lagged military economic ownership (t-1)",
     col = "lightgreen",
     main = "Distribution of Lagged Military Economic Ownership")

# check the distribution of primary completion rate
summary(revised_data$primary_completion_rate) # left-skewed
# to decide whether need to log, check its distribution
hist(revised_data$primary_completion_rate, freq = FALSE,
     xlab = "Primary completion rate",
     col = "coral",
     main = "Distribution of primary completion rate")
# the distribution is fairly symmetrical despite a longer tail toward the left, 
# not need to log

# check the distribution of total factor productivity
summary(revised_data$total_factor_productivity) # slightly left-skewed
# to decide whether need to log, check its distribution
hist(revised_data$total_factor_productivity, freq = FALSE,
     xlab = "Total factor productivity",
     col = "lightblue1",
     main = "Distribution of total factor productivity")
# the distribution is symmetrical, not need to log

# check the distribution of gdp growth
summary(revised_data$gdp_growth) # slightly left-skewed
# to decide whether need to log, check its distribution
hist(revised_data$gdp_growth, freq = FALSE,
     xlab = "GDP growth",
     col = "tomato",
     main = "Distribution of GDP growth")
# the distribution is fairly symmetrical, not need to log

# Create lagged-transformation for GDP growth (t-1) within each country
revised_data <- revised_data %>%
  arrange(country_code, year) %>%
  group_by(country_code) %>%
  mutate(
    gdp_growth_lag1 = lag(gdp_growth, 1)
  ) %>%
  ungroup()

# check the distribution of gdp pc
summary(revised_data$gdp_pc) # heavily right-skewed
# to decide whether need to log, check its distribution
hist(revised_data$gdp_pc, freq = FALSE,
     xlab = "GDP Per Capita",
     col = "gold1",
     main = "Distribution of GDP Per Capita")
# the distribution is fairly symmetrical, need to log

# Create log-transformed and lagged GDP Per Capita (t-1)
library(dplyr)
revised_data <- revised_data %>%
  arrange(country_code, year) %>%
  group_by(country_code) %>%
  mutate(
    gdp_pc_log = log(gdp_pc),
    gdp_pc_log_lag1 = lag(gdp_pc_log, 1)
  ) %>%
  ungroup()

# check the histogram of the lagged log of GDP Per Capita (t-1)
hist(revised_data$gdp_pc_log_lag1, freq = FALSE,
     xlab = "Logged and lagged  GDP Per Capita (t-1)",
     col = "deepskyblue1",
     main = "Distribution of Lagged  GDP Per Capita")
# the distribution is now relatively normal distributed


# create a full summary statistic table to report for each var
# Select numeric variables
num_data <- revised_data[sapply(revised_data, is.numeric)]
# Create summary statistics table
summary_table <- data.frame(
  Variable = names(num_data),
  Min = sapply(num_data, function(x) min(x, na.rm = TRUE)),
  SD = sapply(num_data, function(x) sd(x, na.rm = TRUE)),
  Mean = sapply(num_data, function(x) mean(x, na.rm = TRUE)),
  Median = sapply(num_data, function(x) median(x, na.rm = TRUE)),
  Max = sapply(num_data, function(x) max(x, na.rm = TRUE))
)
# Round to 3 decimal places
summary_table[-1] <- round(summary_table[-1], 3)
# Display
print(summary_table)

### Run bivariate & multivariate models 
## Bivariate model: logged & lagged mil eco ownership and primary completion rate
m1 <- lm(primary_completion_rate ~ mil_eco_own_log_lag1, data = revised_data)
summary(m1) # positive estimate but sigificant, not working

# Extract regression coefficient
beta <- coef(m1)["mil_eco_own_log_lag1"]
# Calculate percentage-point change from x to (x + 1)
pp_change <- beta * log(2)
# Display result
pp_change # 17.64 percentage points
# Plot residuals for regression 
plot(fitted(m1), resid(m1),
     main = "Residuals vs. Fitted Values (M1)",
     xlab = "Fitted Values",
     ylab = "Residuals",
     pch = 19)
abline(h = 0, col = "red", lty = 2)

#### consider: use country-clustered standard errors
library(lmtest)
library(sandwich)
coeftest(m1, vcov = vcovCL(m1, cluster = ~ country_code,
                           data = revised_data))
###########

# Multivariate model: Logged & lagged mil eco ownership and primary completion rate, control gdp growth
m2 <- lm(primary_completion_rate ~ mil_eco_own_log_lag1 + gdp_growth_lag1, data = revised_data) # not sig
summary(m2)
# Extract regression coefficient
beta <- coef(m2)["mil_eco_own_log_lag1"]
# Calculate percentage-point change from x to (x + 1)
pp_change <- beta * log(2)
# Display result
pp_change # 18.54 percentage points
# Plot residuals for regression 
plot(fitted(m2), resid(m2),
     main = "Residuals vs. Fitted Values (M2)",
     xlab = "Fitted Values",
     ylab = "Residuals",
     pch = 19)
abline(h = 0, col = "red", lty = 2)


# Multivariate model:  Logged & lagged mil eco ownership, w/ fixed effects: very significant
m3 <- lm(primary_completion_rate ~ mil_eco_own_log_lag1 + gdp_growth_lag1 + factor(country) + factor(year), data = revised_data)
summary(m3)
####### Note: this is very strong & robust model, explaining 90% of variation in primary completion rate
# Extract regression coefficient
beta <- coef(m3)["mil_eco_own_log_lag1"]
# Calculate percentage-point change from x to (x + 1)
pp_change <- beta * log(2)
# Display result
pp_change # 27.09 percentage points
# Plot residuals for regression 
plot(fitted(m3), resid(m3),
     main = "Residuals vs. Fitted Values (M3)",
     xlab = "Fitted Values",
     ylab = "Residuals",
     pch = 19)
abline(h = 0, col = "red", lty = 2)

## Use Cook's Distance to identify influential outliers in model 3
# Calculate Cook's distance
cooks_d <- cooks.distance(m3)
# Identify rows used in M3
model_rows <- as.integer(rownames(model.frame(m3)))
# Create diagnostic dataset
diagnostics <- revised_data[model_rows, ] %>%
  mutate(cooks_distance = cooks_d)
# Select top 20 influential observations
top20 <- diagnostics %>%
  arrange(desc(cooks_distance)) %>%
  select(
    country,
    country_code,
    year,
    mil_eco_own_log_lag1,
    primary_completion_rate,
    cooks_distance
  ) %>%
  slice_head(n = 20)
# Display results
print(top20, n = 20)
# Plot top 20 influential observations
library(ggplot2)
ggplot(top20, aes(
  x = reorder(paste(country, year), cooks_distance),
  y = cooks_distance
)) +
  geom_col(fill = "steelblue") +
  coord_flip() +
  labs(
    title = "Top 20 Most Influential Country-Year Observations (M3)",
    x = "Country and Year",
    y = "Cook's Distance"
  ) +
  theme_minimal()

# calculate country-clustered standard errors
library(lmtest)
library(sandwich)
coeftest(m3, vcov = vcovCL(m3, cluster = ~ country_code,
                           data = revised_data))

# compare initial and clustered SEs
# Conventional OLS results
summary(m3)
# Country-clustered results
coeftest(
  m3,
  vcov = vcovCL(m3, cluster = ~ country_code, data = revised_data)
)

## Perform a sensitivity test for model 3
## Identify influential observations using Cook's distance
# Conventional threshold
threshold <- 4 / nobs(m3)
# Identify observations above the threshold
which(cooks_d > threshold)
# Count influential observations, excluding NA values
sum(cooks_d > threshold, na.rm = TRUE)
# extract observations used in regression
library(dplyr)
model_data <- model.frame(m3)
# Match model observations to original dataset rows
model_rows <- as.integer(rownames(model_data))
diagnostics <- revised_data[model_rows, ] %>%
  mutate(
    cooks_distance = cooks_d,
    influential = cooks_distance > threshold
  )
# Display influential observations
influential_cases <- diagnostics %>%
  filter(influential == TRUE) %>%
  select(
    country,
    country_code,
    year,
    mil_eco_own_log_lag1,
    primary_completion_rate,
    cooks_distance
  ) %>%
  arrange(desc(cooks_distance))

print(influential_cases, n = Inf)

## Re-calculate the model after excluding influential observations
# Exclude observations above Cook's distance threshold
sensitivity_data <- diagnostics %>%
  filter(cooks_distance <= threshold)
# Re-calculate the original model
m3_sensitivity <- lm(
  formula(m3),
  data = sensitivity_data
)
# Results
summary(m3_sensitivity)

## Apply country-clusterd SEs test again
library(lmtest)
library(sandwich)
# Original country-clustered SE model
original_clustered <- coeftest(
  m3,
  vcov = vcovCL(
    m3,
    cluster = ~ country_code,
    data = revised_data
  )
)
# Sensitivity model
sensitivity_clustered <- coeftest(
  m3_sensitivity,
  vcov = vcovCL(
    m3_sensitivity,
    cluster = ~ country_code,
    data = sensitivity_data
  )
)
# Compare main IV 
original_clustered["mil_eco_own_log_lag1", ]
sensitivity_clustered["mil_eco_own_log_lag1", ]
# Create a comparison table for interpretation
comparison <- data.frame(
  Model = c("Original model", "Excluding influential observations"),
  Coefficient = c(
    original_clustered["mil_eco_own_log_lag1", "Estimate"],
    sensitivity_clustered["mil_eco_own_log_lag1", "Estimate"]
  ),
  Clustered_SE = c(
    original_clustered["mil_eco_own_log_lag1", "Std. Error"],
    sensitivity_clustered["mil_eco_own_log_lag1", "Std. Error"]
  ),
  P_value = c(
    original_clustered["mil_eco_own_log_lag1", "Pr(>|t|)"],
    sensitivity_clustered["mil_eco_own_log_lag1", "Pr(>|t|)"]
  )
)

print(comparison)

# Lag IV by 2 years: 
library(dplyr)
revised_data <- revised_data %>%
  arrange(country, year) %>%
  group_by(country) %>%
  mutate(
    mil_eco_own_log = log1p(mil_eco_own_std),
    mil_eco_own_log_lag2 = lag(mil_eco_own_log, 2),
    gdp_growth_lag2 = lag(gdp_growth, 2)
  ) %>%
  ungroup()

# Multivariate model: 2-year-lagged & logged IV, control 2-year lagged gdp growth, w/ fixed effects
m4 <- lm(primary_completion_rate ~ mil_eco_own_log_lag2 + gdp_growth_lag2 + factor(country) + factor(year), data = revised_data)
summary(m4) # statistically significant, explain 89.9% of variation in primary completion rate
# Extract regression coefficient
beta <- coef(m4)["mil_eco_own_log_lag2"]
# Calculate percentage-point change from x to (x + 1)/ one-unit change
pp_change <- beta * log(2)
# Display result
pp_change # 24.81 percentage points
# Plot residuals for regression 
plot(fitted(m4), resid(m4),
     main = "Residuals vs. Fitted Values (M4)",
     xlab = "Fitted Values",
     ylab = "Residuals",
     pch = 19)
abline(h = 0, col = "red", lty = 2)

# Lag IVs by 3 years: 
library(dplyr)
revised_data <- revised_data %>%
  arrange(country, year) %>%
  group_by(country) %>%
  mutate(
    mil_eco_own_log = log1p(mil_eco_own_std),
    mil_eco_own_log_lag3 = lag(mil_eco_own_log, 3),
    gdp_growth_lag3 = lag(gdp_growth, 3)
  ) %>%
  ungroup()

# Multivariate model: 3-year-lagged & logged IV, control 3-year-lagged gdp growth, w/ fixed effects
m5 <- lm(primary_completion_rate ~ mil_eco_own_log_lag3 + gdp_growth_lag3 + factor(country) + factor(year), data = revised_data)
summary(m5) # statistically significant, explain 89.86% of variation in primary completion rate
# Extract regression coefficient
beta <- coef(m5)["mil_eco_own_log_lag3"]
# Calculate percentage-point change from x to (x + 1)/ one-unit change
pp_change <- beta * log(2)
# Display result
pp_change # 17.39 percentage points
# Plot residuals for regression 
plot(fitted(m5), resid(m5),
     main = "Residuals vs. Fitted Values (M5)",
     xlab = "Fitted Values",
     ylab = "Residuals",
     pch = 19)
abline(h = 0, col = "red", lty = 2)

# Lag IV by 4 years: 
library(dplyr)
revised_data <- revised_data %>%
  arrange(country, year) %>%
  group_by(country) %>%
  mutate(
    mil_eco_own_log = log1p(mil_eco_own_std),
    mil_eco_own_log_lag4 = lag(mil_eco_own_log, 4),
    gdp_growth_lag4 = lag(gdp_growth, 4)
  ) %>%
  ungroup()

# Multivariate model: 4-year-lagged & logged IV, control 4-yr-lagged gdp growth, w/ fixed effects
m6 <- lm(primary_completion_rate ~ mil_eco_own_log_lag4 + gdp_growth_lag4 + factor(country) + factor(year), data = revised_data)
summary(m6) # no longer statistically significant

# Extract regression coefficient
beta <- coef(m6)["mil_eco_own_log_lag4"]
# Calculate percentage-point change from x to (x + 1)/ one-unit change
pp_change <- beta * log(2)
# Display result
pp_change # 13.69 percentage points
# Plot residuals for regression 
plot(fitted(m6), resid(m6),
     main = "Residuals vs. Fitted Values (M6)",
     xlab = "Fitted Values",
     ylab = "Residuals",
     pch = 19)
abline(h = 0, col = "red", lty = 2)

## Print the coefficient, clustered SE, & p-value for all lagged models
library(lmtest)
library(sandwich)

# Put all models into a list
models <- list(
  Lag1 = m3,
  Lag2 = m4,
  Lag3 = m5,
  Lag4 = m6
)
# Corresponding lagged independent variables
lag_vars <- paste0("mil_eco_own_log_lag", 1:4)
# Extract coefficients, ordinary SEs, and p-values
results <- do.call(rbind, lapply(seq_along(models), function(i) {
  
  model <- models[[i]]
  term <- lag_vars[i]
  
  # Get ordinary OLS results
  model_summary <- summary(model)$coefficients
  
  data.frame(
    Model = names(models)[i],
    Coefficient = model_summary[term, "Estimate"],
    SE = model_summary[term, "Std. Error"],
    P_value = model_summary[term, "Pr(>|t|)"],
    N = nobs(model)
  )
}))

# Comparison table for four lagged models
print(results, digits = 4)


## Multivariate model: logged & lagged mil eco ownership and total factor productivity, control GDP per capita
m7 <- lm(total_factor_productivity ~ mil_eco_own_log_lag1 + gdp_pc_log_lag1, data = revised_data)
summary(m7)
# Extract regression coefficient for 1 year-lagged log military economic ownership 
beta <- coef(m7)["mil_eco_own_log_lag1"]
# Calculate percentage-point change from x to (x + 1)/ one-unit change
pp_change <- beta * log(2)
# Display result
pp_change # 2.62 percentage points
# Extract regression coefficient for 1 year-lagged log of GDP per capita
beta <- coef(m7)["gdp_pc_log_lag1"]
# Calculate percentage-point change from x to (x + 1)/ one-unit change
pp_change_2 <- beta * log(2)
# Display result
pp_change_2 # 0.11 percentage points
# Plot residuals for regression 
plot(fitted(m7), resid(m7),
     main = "Residuals vs. Fitted Values (M7)",
     xlab = "Fitted Values",
     ylab = "Residuals",
     pch = 19)
abline(h = 0, col = "red", lty = 2)

### Lag IVs by 2 years before running multivariate with total factor productivity
library(dplyr)
revised_data <- revised_data %>%
  arrange(country, year) %>%
  group_by(country) %>%
  mutate(
    mil_eco_own_log = log1p(mil_eco_own_std),
    mil_eco_own_log_lag2 = lag(mil_eco_own_log, 2),
    gdp_pc_log_lag2 = log(gdp_pc_log, 2)
  ) %>%
  ungroup()
## Multivariate model: logged & lagged mil eco ownership and total factor productivity, control GDP per capita, w/ fixed effects
m8 <- lm(total_factor_productivity ~ mil_eco_own_log_lag2 + gdp_pc_log_lag2 + factor(country) + factor(year), data = revised_data)
summary(m8)
# Extract regression coefficient for 2 year-lagged log military economic ownership 
beta <- coef(m8)["mil_eco_own_log_lag2"]
# Calculate percentage-point change from x to (x + 1)/ one-unit change
pp_change <- beta * log(2)
# Display result
pp_change # 4.90 percentage points
# Plot residuals for regression 
plot(fitted(m8), resid(m8),
     main = "Residuals vs. Fitted Values (M8)",
     xlab = "Fitted Values",
     ylab = "Residuals",
     pch = 19)
abline(h = 0, col = "red", lty = 2)

### Lag IVs by 3 years before running multivariate with total factor productivity
library(dplyr)
revised_data <- revised_data %>%
  arrange(country, year) %>%
  group_by(country) %>%
  mutate(
    mil_eco_own_log = log1p(mil_eco_own_std),
    mil_eco_own_log_lag3 = lag(mil_eco_own_log, 3),
    gdp_pc_log_lag3 = log(gdp_pc_log, 3)
  ) %>%
  ungroup()
## Multivariate model: logged & lagged mil eco ownership and total factor productivity, control GDP per capita, w/ fixed effects
m9 <- lm(total_factor_productivity ~ mil_eco_own_log_lag3 + gdp_pc_log_lag3 + factor(country) + factor(year), data = revised_data)
summary(m9)
# Extract regression coefficient for 3 year-lagged log military economic ownership 
beta <- coef(m9)["mil_eco_own_log_lag3"]
# Calculate percentage-point change from x to (x + 1)/ one-unit change
pp_change <- beta * log(2)
# Display result
pp_change # 4.89 percentage points
# Plot residuals for regression 
plot(fitted(m9), resid(m9),
     main = "Residuals vs. Fitted Values (M9)",
     xlab = "Fitted Values",
     ylab = "Residuals",
     pch = 19)
abline(h = 0, col = "red", lty = 2)

### Lag IVs by 4 years before running multivariate with total factor productivity
revised_data <- revised_data %>%
  arrange(country, year) %>%
  group_by(country) %>%
  mutate(
    mil_eco_own_log = log1p(mil_eco_own_std),
    mil_eco_own_log_lag4 = lag(mil_eco_own_log, 4),
    gdp_pc_log_lag4 = log(gdp_pc_log, 4)
  ) %>%
  ungroup()
## Multivariate model: logged & lagged mil eco ownership and total factor productivity, control GDP per capita, w/ fixed effects
m10 <- lm(total_factor_productivity ~ mil_eco_own_log_lag4 + gdp_pc_log_lag4 + factor(country) + factor(year), data = revised_data)
summary(m10)
# Extract regression coefficient for 4 year-lagged log military economic ownership 
beta <- coef(m10)["mil_eco_own_log_lag4"]
# Calculate percentage-point change from x to (x + 1)/ one-unit change
pp_change <- beta * log(2)
# Display result
pp_change # 6.08 percentage points
# Plot residuals for regression 
plot(fitted(m10), resid(m10),
     main = "Residuals vs. Fitted Values (M10)",
     xlab = "Fitted Values",
     ylab = "Residuals",
     pch = 19)
abline(h = 0, col = "red", lty = 2)

### Lag IVs by 5 years before running multivariate with total factor productivity
revised_data <- revised_data %>%
  arrange(country, year) %>%
  group_by(country) %>%
  mutate(
    mil_eco_own_log = log1p(mil_eco_own_std),
    mil_eco_own_log_lag5 = lag(mil_eco_own_log, 5),
    gdp_pc_log_lag5 = log(gdp_pc_log, 5)
  ) %>%
  ungroup()
## Multivariate model: logged & lagged mil eco ownership and total factor productivity, control GDP per capita, w/ fixed effects
m11 <- lm(total_factor_productivity ~ mil_eco_own_log_lag5 + gdp_pc_log_lag5 + factor(country) + factor(year), data = revised_data)
summary(m11)
# Extract regression coefficient for 5 year-lagged log military economic ownership 
beta <- coef(m11)["mil_eco_own_log_lag5"]
# Calculate percentage-point change from x to (x + 1)/ one-unit change
pp_change <- beta * log(2)
# Display result
pp_change # 9.48 percentage points
# Plot residuals for regression 
plot(fitted(m11), resid(m11),
     main = "Residuals vs. Fitted Values (M11)",
     xlab = "Fitted Values",
     ylab = "Residuals",
     pch = 19)
abline(h = 0, col = "red", lty = 2)

### Lag IVs by 6 years before running multivariate with total factor productivity
revised_data <- revised_data %>%
  arrange(country, year) %>%
  group_by(country) %>%
  mutate(
    mil_eco_own_log = log1p(mil_eco_own_std),
    mil_eco_own_log_lag6 = lag(mil_eco_own_log, 6),
    gdp_pc_log_lag6 = log(gdp_pc_log, 6)
  ) %>%
  ungroup()
## Multivariate model: logged & lagged mil eco ownership and total factor productivity, control GDP per capita, w/ fixed effects
m12 <- lm(total_factor_productivity ~ mil_eco_own_log_lag6 + gdp_pc_log_lag6 + factor(country) + factor(year), data = revised_data)
summary(m12)
# Extract regression coefficient for 6 year-lagged log military economic ownership 
beta <- coef(m12)["mil_eco_own_log_lag6"]
# Calculate percentage-point change from x to (x + 1)/ one-unit change
pp_change <- beta * log(2)
# Display result
pp_change # 8.28 percentage points
# Plot residuals for regression 
plot(fitted(m12), resid(m12),
     main = "Residuals vs. Fitted Values (M12)",
     xlab = "Fitted Values",
     ylab = "Residuals",
     pch = 19)
abline(h = 0, col = "red", lty = 2)

### Lag IVs by 7 years before running multivariate with total factor productivity
revised_data <- revised_data %>%
  arrange(country, year) %>%
  group_by(country) %>%
  mutate(
    mil_eco_own_log = log1p(mil_eco_own_std),
    mil_eco_own_log_lag7 = lag(mil_eco_own_log, 7),
    gdp_pc_log_lag7 = log(gdp_pc_log, 7)
  ) %>%
  ungroup()
## Multivariate model: logged & lagged mil eco ownership and total factor productivity, control GDP per capita, w/ fixed effects
m13 <- lm(total_factor_productivity ~ mil_eco_own_log_lag7 + gdp_pc_log_lag7 + factor(country) + factor(year), data = revised_data)
summary(m13)
# Extract regression coefficient for 7 year-lagged log military economic ownership 
beta <- coef(m13)["mil_eco_own_log_lag7"]
# Calculate percentage-point change from x to (x + 1)/ one-unit change
pp_change <- beta * log(2)
# Display result
pp_change # 6.57 percentage points
# Plot residuals for regression 
plot(fitted(m13), resid(m13),
     main = "Residuals vs. Fitted Values (M13)",
     xlab = "Fitted Values",
     ylab = "Residuals",
     pch = 19)
abline(h = 0, col = "red", lty = 2)

## Create a CI plot for coefficients of all lagged models with DV: total factor productivity
library(ggplot2)
# Store models 7–13
models_lag <- list(
  "Lag 1" = m7,
  "Lag 2" = m8,
  "Lag 3" = m9,
  "Lag 4" = m10,
  "Lag 5" = m11,
  "Lag 6" = m12,
  "Lag 7" = m13
)

# Extract estimates and 95% confidence intervals
results_lag <- do.call(rbind, lapply(1:7, function(i) {
  
  model <- models_lag[[i]]
  term <- lag_vars[i]
  
  coef_table <- summary(model)$coefficients
  
  estimate <- coef_table[term, "Estimate"]
  se <- coef_table[term, "Std. Error"]
  df <- df.residual(model)
  
  # 95% confidence interval
  critical_value <- qt(0.975, df)
  
  data.frame(
    Lag = i,
    Model = paste0("Model ", i + 6),
    Coefficient = estimate,
    SE = se,
    Lower = estimate - critical_value * se,
    Upper = estimate + critical_value * se,
    P_value = coef_table[term, "Pr(>|t|)"],
    N = nobs(model)
  )
}))

# Print results
print(results_lag, digits = 4)

# Make coefficient plot with 95% confidence intervals
library(ggplot2)
ggplot(results_lag, aes(x = Lag, y = Coefficient)) +
  
  # Zero reference line
  geom_hline(
    yintercept = 0,
    linetype = "dashed",
    color = "#9CA3AF",
    linewidth = 0.7
  ) +
  
  # 95% confidence intervals
  geom_errorbar(
    aes(ymin = Lower, ymax = Upper),
    width = 0.12,
    color = "#315B7D",
    linewidth = 1.1
  ) +
  
  # Coefficient line
  geom_line(
    color = "#17365D",
    linewidth = 1.4
  ) +
  
  # Coefficient points
  geom_point(
    color = "#315B7D",
    fill = "#A9D0D9",
    size = 4,
    shape = 21,
    stroke = 1.2
  ) +
  
  # Coefficient labels
  geom_text(
    aes(label = sprintf("%.2f", Coefficient)),
    vjust = 1.8,
    size = 3.8,
    color = "#17365D",
    fontface = "bold"
  ) +
  
  # X-axis
  scale_x_continuous(
    breaks = 1:7,
    labels = paste0("Lag ", 1:7)
  ) +
  
  labs(
    title = "Dynamic Effects of Military Economic Ownership on TFP",
    subtitle = "OLS estimates with 95% confidence intervals",
    x = "Lagged Military Economic Ownership (Years)",
    y = "Coefficient on Total Factor Productivity"
  ) +
  
  # Professional academic theme
  theme_classic(base_size = 13) +
  
  theme(
    plot.title = element_text(
      face = "bold",
      size = 15,
      color = "#17365D"
    ),
    plot.subtitle = element_text(
      size = 11,
      color = "#64748B"
    ),
    axis.title = element_text(
      face = "bold",
      color = "#333333"
    ),
    axis.text = element_text(
      color = "#333333",
      size = 11
    ),
    axis.line = element_line(
      color = "#64748B",
      linewidth = 0.5
    ),
    axis.ticks = element_line(color = "#64748B"),
    panel.grid = element_blank(),
    plot.title.position = "plot"
  )

## Make 95% CIs plot using country-clustered standard errors
library(dplyr)
library(ggplot2)
library(lmtest)
library(sandwich)

models_lag <- list(
  "Lag 1" = m7,
  "Lag 2" = m8,
  "Lag 3" = m9,
  "Lag 4" = m10,
  "Lag 5" = m11,
  "Lag 6" = m12,
  "Lag 7" = m13
)
lag_vars <- paste0("mil_eco_own_log_lag", 1:7)
# compute SEs and CIs
results_clustered <- do.call(rbind, lapply(1:7, function(i) {
  
  original_model <- models_lag[[i]]
  term <- lag_vars[i]
  
  # Identify observations used in the original model
  model_rows <- match(
    rownames(model.frame(original_model)),
    rownames(revised_data)
  )
  
  if (anyNA(model_rows)) {
    stop("Cannot match model observations to revised_data. Check row names.")
  }
  
  # Recover the corresponding country identifiers
  d <- revised_data[model_rows, , drop = FALSE]
  
  # Remove missing country identifiers
  d <- d %>%
    filter(!is.na(country), trimws(as.character(country)) != "")
  
  # Refit the same model on the matched observations
  model <- lm(formula(original_model), data = d)
  
  # Country-clustered variance-covariance matrix
  vc <- vcovCL(
    model,
    cluster = d$country,
    type = "HC1"
  )
  
  # Number of country clusters
  G <- length(unique(d$country))
  
  # Clustered coefficient test, using G - 1 degrees of freedom
  clustered <- coeftest(model, vcov. = vc, df = G - 1)
  
  # Extract coefficient and clustered SE
  estimate <- clustered[term, "Estimate"]
  se <- clustered[term, "Std. Error"]
  
  # 95% confidence interval using cluster degrees of freedom
  critical_value <- qt(0.975, df = G - 1)
  
  data.frame(
    Lag = i,
    Model = paste0("Model ", i + 6),
    Coefficient = estimate,
    Clustered_SE = se,
    Lower = estimate - critical_value * se,
    Upper = estimate + critical_value * se,
    P_value = clustered[term, "Pr(>|t|)"],
    N = nobs(model),
    Countries = G
  )
}))

# Print results
print(results_clustered, digits = 4)
# Make a plot
ggplot(results_clustered, aes(x = Lag, y = Coefficient)) +
  # Zero reference line
  geom_hline(
    yintercept = 0,
    linetype = "dashed",
    color = "#B0A7A3",
    linewidth = 0.7
  ) +
  
  # 95% clustered confidence intervals
  geom_errorbar(
    aes(ymin = Lower, ymax = Upper),
    width = 0.12,
    color = "#A34A5A",
    linewidth = 1.1
  ) +
  
  # Coefficient line
  geom_line(
    color = "#762D43",
    linewidth = 1.5
  ) +
  
  # Coefficient points
  geom_point(
    color = "#762D43",
    fill = "#D99AA6",
    size = 4,
    shape = 21,
    stroke = 1.2
  ) +
  
  # Coefficient labels
  geom_text(
    aes(label = sprintf("%.2f", Coefficient)),
    vjust = 1.8,
    size = 3.5,
    color = "#762D43",
    fontface = "bold"
  ) +
  
  scale_x_continuous(
    breaks = 1:7,
    labels = paste0("Lag ", 1:7)
  ) +
  
  labs(
    title = "Dynamic Effects of Military Economic Ownership on TFP",
    subtitle = "Country-clustered estimates with 95% confidence intervals",
    x = "Lagged Military Economic Ownership (Years)",
    y = "Coefficient on Total Factor Productivity"
  ) +
  
  theme_classic(base_size = 13) +
  
  theme(
    plot.title = element_text(
      face = "bold", size = 15, color = "#762D43"
    ),
    plot.subtitle = element_text(
      size = 11, color = "#74666A"
    ),
    axis.title = element_text(
      face = "bold", color = "#333333"
    ),
    axis.text = element_text(color = "#333333"),
    axis.line = element_line(color = "#8C777C"),
    panel.grid = element_blank()
  )
