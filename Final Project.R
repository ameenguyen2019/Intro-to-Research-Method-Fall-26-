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
    mil_eco_own_log_lag2 = lag(mil_eco_own_log, 2)
  ) %>%
  ungroup()

# Multivariate model: 2-year-lagged & logged IV, control lagged gdp growth, w/ fixed effects: both negative beta, super sig (need report)
m4 <- lm(primary_completion_rate ~ mil_eco_own_log_lag2 + gdp_growth_lag1 + factor(country) + factor(year), data = revised_data)
summary(m4) # statistically significant, explain 89.9% of variation in primary completion rate
# Extract regression coefficient
beta <- coef(m4)["mil_eco_own_log_lag2"]
# Calculate percentage-point change from x to (x + 1)/ one-unit change
pp_change <- beta * log(2)
# Display result
pp_change # 24.90 percentage points
# Plot residuals for regression 
plot(fitted(m4), resid(m4),
     main = "Residuals vs. Fitted Values (M4)",
     xlab = "Fitted Values",
     ylab = "Residuals",
     pch = 19)
abline(h = 0, col = "red", lty = 2)

# Lag IV by 3 years: 
library(dplyr)
revised_data <- revised_data %>%
  arrange(country, year) %>%
  group_by(country) %>%
  mutate(
    mil_eco_own_log = log1p(mil_eco_own_std),
    mil_eco_own_log_lag3 = lag(mil_eco_own_log, 3)
  ) %>%
  ungroup()

# Multivariate model: 3-year-lagged & logged IV, control lagged gdp growth, w/ fixed effects: both negative beta, super sig (need report)
m5 <- lm(primary_completion_rate ~ mil_eco_own_log_lag3 + gdp_growth_lag1 + factor(country) + factor(year), data = revised_data)
summary(m5) # statistically significant, explain 89.83% of variation in primary completion rate
# Extract regression coefficient
beta <- coef(m5)["mil_eco_own_log_lag3"]
# Calculate percentage-point change from x to (x + 1)/ one-unit change
pp_change <- beta * log(2)
# Display result
pp_change # 16.81 percentage points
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
    mil_eco_own_log_lag4 = lag(mil_eco_own_log, 4)
  ) %>%
  ungroup()

# Multivariate model: 4-year-lagged & logged IV, control lagged gdp growth, w/ fixed effects
m6 <- lm(primary_completion_rate ~ mil_eco_own_log_lag4 + gdp_growth_lag1 + factor(country) + factor(year), data = revised_data)
summary(m6) # 
# Extract regression coefficient
beta <- coef(m6)["mil_eco_own_log_lag4"]
# Calculate percentage-point change from x to (x + 1)/ one-unit change
pp_change <- beta * log(2)
# Display result
pp_change # 13.37 percentage points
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

##### continue
## Multivariate model: logged & lagged mil eco ownership and total factor productivity, control GDP per capita
m7 <- lm(total_factor_productivity ~ mil_eco_own_log_lag1 + gdp_pc_log_lag1, data = revised_data)
summary(m7)

# Multivariate model: logged & lagged mil eco ownership and total factor productivity, control GDP per capita, w/ fixed effects
m8 <- lm(total_factor_productivity ~ mil_eco_own_log_lag1 + gdp_pc_log_lag1 + factor(country) + factor(year), data = revised_data)
summary(m8)

m3.2 <- lm(total_factor_productivity ~ mil_eco_own_log_lag10, data = revised_data)
summary(m3.2) # not significant

# w/ fixed effects: 
m3.3 <- lm(total_factor_productivity ~ mil_eco_own_log_lag10 + factor(country) + factor(year), data = revised_data)
summary(m3.3) # not significant


