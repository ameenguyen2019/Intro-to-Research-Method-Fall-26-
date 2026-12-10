############# Final Project ###############
setwd("~/Dropbox/My Mac (Apple’s MacBook Air)/Desktop/Purdue/Fall 2026/PS Methodology/Final project/Final dataset/GDP growth")

## Load Military Involvement in Economy dataset 
library(readxl)
# include na: Import "NA" as missing values
military_economy <- read_excel("~/Dropbox/My Mac (Apple’s MacBook Air)/Desktop/Purdue/Fall 2026/PS Methodology/Final project/Final dataset/M3-Dataset-V1.xlsx", na = c("", "NA"))

# the number of missing observations in each variable
colSums(is.na(military_economy))
View(military_economy)
dim(military_economy)
summary(military_economy$mil_eco_own_std)

## remove unnecessary columns
library(dplyr)
military_economy <- military_economy %>%
  select(country_iso3c, countryname_standard, year, mil_eco_own_std) %>%
  rename(
    country_code = country_iso3c,
    country = countryname_standard
  )
View(military_economy)

## Load V-Dem (v2x_regime)
library(haven)
v_dem <- read_dta("~/Dropbox/My Mac (Apple’s MacBook Air)/Desktop/Purdue/Fall 2026/PS Methodology/Final project/Final dataset/vdem.dta")
View(v_dem)

## Merge V-Dem Regime into Military Economy dataset 
# Rename country identifier in V-Dem
v_dem <- v_dem %>%
  rename(country = country_name)

# Select country-year identifiers and regime classification
v_dem_regime <- v_dem %>%
  select(country, year, v2x_regime)
# Keep only autocracies (0: closed autocracy & 1: electoral autocracy)
v_dem_regime <- v_dem_regime %>%
  filter(v2x_regime %in% c(0, 1))
View(v_dem_regime)
# Merge using "inner_join" to keep only country-year obs that appear in both datasets
library(dplyr)
military_economy_autocracy <- military_economy %>%
  inner_join(
    v_dem_regime,
    by = c("country", "year")
  )
View(military_economy_autocracy)

# Number of observations
nrow(military_economy_autocracy) # 2149 obs
# Number of countries
n_distinct(military_economy_autocracy$country_code) # 107
# Missing obs in each variable
colSums(is.na(military_economy_autocracy))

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

military_economy_autocracy <- military_economy_autocracy %>%
  mutate(country_code = as.character(country_code),
         year = as.integer(year))

# Merge 5 datasets using only joint country-year observations
library(dplyr)
final_data <- military_economy_autocracy %>%
  left_join(
    productivity_long %>%
      select(country_code, year, total_factor_productivity),
    by = c("country_code", "year")
  ) %>%
  left_join(
    investment_long %>%
      select(country_code, year, primary_completion_rate),
    by = c("country_code", "year")
  ) %>%
  left_join(
    gdp_growth_long %>%
      select(country_code, year, gdp_growth),
    by = c("country_code", "year")
  ) %>%
  left_join(
    gdp_pc_long %>%
      select(country, year, gdp_pc),
    by = c("country", "year")
  ) %>%
  arrange(country_code, year)
View(final_data)

# Number of observations
nrow(final_data) # 2149
# Check regime classification
table(final_data$v2x_regime, useNA = "ifany") # 701 closed & 1448 electoral autocracies
# Check missing values
colSums(is.na(final_data))

# Save my final dataset
write.csv(
  final_data,
  "final_country_year_panel.csv",
  row.names = FALSE
)

####### Load final dataset
merge_data <- read.csv("~/Dropbox/My Mac (Apple’s MacBook Air)/Desktop/Purdue/Fall 2026/PS Methodology/Final project/Final dataset/GDP growth/final_country_year_panel.csv")
View(merge_data) # from 1990-2020
dim(merge_data) # 2149 obs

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

# check the distribution of military economy
summary(merge_data$mil_eco_own_std) # a bit right-skewed
# to decide whether need to log, check its distribution
hist(merge_data$mil_eco_own_std, freq = FALSE,
     xlab = "The proportion of military-owned enterprises",
     col = "plum2",
     main = "Distribution of military-owned enterprises")
# the distribution is right-skewed with a few outliers, need to log

# Create log-transformed and lagged military economic ownership
library(dplyr)
merge_data <- merge_data %>%
  arrange(country_code, year) %>%
  group_by(country_code) %>%
  mutate(
    mil_eco_own_log = log1p(mil_eco_own_std),
    mil_eco_own_log_lag1 = lag(mil_eco_own_log, 1)
  ) %>%
  ungroup()

# check the histogram of the lagged log of military economic ownership (t-1)
hist(merge_data$mil_eco_own_log_lag1, freq = FALSE,
     xlab = "Logged and lagged military economic ownership (t-1)",
     col = "lightgreen",
     main = "Distribution of Lagged Military Economic Ownership")

# check the distribution of primary completion rate
summary(merge_data$primary_completion_rate) # left-skewed
# to decide whether need to log, check its distribution
hist(merge_data$primary_completion_rate, freq = FALSE,
     xlab = "Primary completion rate",
     col = "coral",
     main = "Distribution of primary completion rate")
# Calculate skewness
x <- na.omit(merge_data$primary_completion_rate)
mean((x - mean(x))^3) / sd(x)^3 # -0.54
# the distribution is moderately left-skewed, not severe
# So I don't do log transformation

# check the distribution of total factor productivity
summary(merge_data$total_factor_productivity) # slightly left-skewed
# to decide whether need to log, check its distribution
hist(merge_data$total_factor_productivity, freq = FALSE,
     xlab = "Total factor productivity",
     col = "lightblue1",
     main = "Distribution of total factor productivity")
# the distribution is symmetrical, not need to log

# check the distribution of gdp growth
summary(merge_data$gdp_growth) # slightly left-skewed
# to decide whether need to log, check its distribution
hist(merge_data$gdp_growth, freq = FALSE,
     xlab = "GDP growth",
     col = "tomato",
     main = "Distribution of GDP growth")
# the distribution is fairly symmetrical, not need to log

# Create lagged-transformation for GDP growth (t-1) within each country
merge_data <- merge_data %>%
  arrange(country_code, year) %>%
  group_by(country_code) %>%
  mutate(
    gdp_growth_lag1 = lag(gdp_growth, 1)
  ) %>%
  ungroup()

# check the distribution of GDP Per Capita 
summary(merge_data$gdp_pc) # heavily right-skewed
# to decide whether need to log, check its distribution
hist(merge_data$gdp_pc, freq = FALSE,
     xlab = "GDP Per Capita",
     col = "gold1",
     main = "Distribution of GDP Per Capita")
# the distribution is right-skewed, need to log

# Create log-transformed and lagged GDP Per Capita (t-1)
library(dplyr)
merge_data <- merge_data %>%
  arrange(country_code, year) %>%
  group_by(country_code) %>%
  mutate(
    gdp_pc_log = log(gdp_pc),
    gdp_pc_log_lag1 = lag(gdp_pc_log, 1)
  ) %>%
  ungroup()

# check the histogram of the lagged log of GDP Per Capita (t-1)
hist(merge_data$gdp_pc_log_lag1, freq = FALSE,
     xlab = "Logged and lagged  GDP Per Capita (t-1)",
     col = "deepskyblue1",
     main = "Distribution of Lagged  GDP Per Capita")
# the distribution is now relatively normal distributed, with a bit longer tail to the right


# create a full summary statistic table to report for each var
library(stargazer)
# Select numeric variables
num_data <- merge_data[sapply(merge_data, is.numeric)]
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
# Make professional summary table
stargazer(
  summary_table,
  type = "latex",
  summary = FALSE,
  title = "Summary Statistics",
  label = "tab:summary_stats",
  rownames = FALSE,
  digits = 3,
  align = FALSE,
  header = FALSE,
  notes = "Summary statistics are calculated using available non-missing observations.",
  notes.align = "l",
  out = "summary_statistics.tex"
)


### Run bivariate & multivariate models 
## Bivariate model: logged & lagged mil eco ownership and primary completion rate
m1 <- lm(primary_completion_rate ~ mil_eco_own_log_lag1, data = merge_data)
summary(m1) # positive estimate but significant

# Extract regression coefficient
beta <- coef(m1)["mil_eco_own_log_lag1"]
# Calculate percentage-point change from x to (x + 1)
pp_change <- beta * log(2)
pp_change # 31.61 percentage points
# Plot residuals for regression 
plot(fitted(m1), resid(m1),
     main = "Residuals vs. Fitted Values (M1)",
     xlab = "Fitted Values",
     ylab = "Residuals",
     pch = 19)
abline(h = 0, col = "red", lty = 2)


## Multivariate model: Logged & lagged mil eco ownership and primary completion rate, control gdp growth
m2 <- lm(primary_completion_rate ~ mil_eco_own_log_lag1 + gdp_growth_lag1, data = merge_data) 
summary(m2)
# Extract regression coefficient
beta <- coef(m2)["mil_eco_own_log_lag1"]
# Calculate percentage-point change from x to (x + 1)
pp_change <- beta * log(2)
pp_change # 32.54 percentage points
# Plot residuals for regression 
plot(fitted(m2), resid(m2),
     main = "Residuals vs. Fitted Values (M2)",
     xlab = "Fitted Values",
     ylab = "Residuals",
     pch = 19)
abline(h = 0, col = "red", lty = 2)


# Multivariate model:  Logged & lagged mil eco ownership, w/ fixed effects: very statistically significant at 0.001 level
m3 <- lm(primary_completion_rate ~ mil_eco_own_log_lag1 + gdp_growth_lag1 + factor(country) + factor(year), data = merge_data)
summary(m3)
####### Note: this is very strong & robust model, explaining 88.18% of variation in primary completion rate
# Extract regression coefficient
beta <- coef(m3)["mil_eco_own_log_lag1"]
# Calculate percentage-point change from x to (x + 1)
pp_change <- beta * log(2)
pp_change # 44.43 percentage points
# Plot residuals for regression 
plot(fitted(m3), resid(m3),
     main = "Residuals vs. Fitted Values (M3)",
     xlab = "Fitted Values",
     ylab = "Residuals",
     pch = 19)
abline(h = 0, col = "red", lty = 2)

## Make prediction plots for model 3: Is the significance a lot?
## Step 1: A realistic change in X 
summary(merge_data$mil_eco_own_log_lag1)

# Which country has the highest military economic ownership, and how far is it from the rest?
merge_data[which.max(merge_data$mil_eco_own_log_lag1), ] # Cuba (2011)

# A realistic change: from the first quartile (0) to the third (0.004) 
# Half of all countries sit between these two values.
# The maximum, 0.999, is Cuba alone

## Step 2: Predicted values with 95% CIs 
# Convert country and year into factors before prediction
merge_data$country <- as.factor(merge_data$country)
merge_data$year <- as.factor(merge_data$year)

# Two scenarios. Only military economic ownership changes; gdp_growth_lag1 is held at its mean.
new <- data.frame(
  mil_eco_own_log_lag1 = c(0, 0.004),
  gdp_growth_lag1 = rep(
    mean(merge_data$gdp_growth_lag1, na.rm = TRUE), 2
  ),
  country = factor(
    rep(m3$xlevels$`factor(country)`[1], 2),   # because IV is lagged 1 yr, the reference category is 1991
    levels = m3$xlevels$`factor(country)`
  ),
  year = factor(
    rep(m3$xlevels$`factor(year)`[1], 2),
    levels = m3$xlevels$`factor(year)`
  )
)

# Compute predicted values & 95% CIs
pred <- predict(
  m3,
  newdata = new,
  interval = "confidence",
  level = 0.95
)

pred
                    
pred <- predict(m3, newdata = new, interval = "confidence")
round(pred, 1)

# Growth of 0%: predicted primary completion rate 44.6 (95% CI: 34.9 to 54.3)
# Growth of 0.004%: predicted primary completion rate 44.3 (95% CI:  34.6 to 54.1)
# The increase in the value of lagged & logged military economic ownership from 0 to 0.004 
# is associated w/ a decrease in predicted primary completion rate from 44.6 to 44.3

## Step 3. Plot it: predictions over the whole range of military economic ownership 
x_range <- quantile(
  merge_data$mil_eco_own_log_lag1,
  probs = c(0.01, 0.99),
  na.rm = TRUE
)

grid <- data.frame(
  mil_eco_own_log_lag1 = seq(
    x_range[1], x_range[2], length.out = 100
  ),
  gdp_growth_lag1 = rep(
    mean(merge_data$gdp_growth_lag1, na.rm = TRUE), 100
  ),
  country = factor(
    rep(m3$xlevels$`factor(country)`[1], 100),
    levels = m3$xlevels$`factor(country)`
  ),
  year = factor(
    rep(m3$xlevels$`factor(year)`[1], 100),
    levels = m3$xlevels$`factor(year)`
  )
)
                   

p <- predict(m3, newdata = grid, interval = "confidence", level = 0.95)

# Make a plot
plot(
  grid$mil_eco_own_log_lag1,
  p[, "fit"],
  type = "l",
  lwd = 2,
  col = "steelblue4",
  ylim = range(p[, c("lwr", "upr")], na.rm = TRUE),
  xlab = "Log Military Economic Ownership (t-1)",
  ylab = "Predicted Primary Completion Rate (%)",
  bty = "l",
  cex.lab = 0.9,
  cex.axis = 0.85
)                                

# Add 95% CIs
lines(
  grid$mil_eco_own_log_lag1,
  p[, "lwr"],
  lty = "dashed",
  lwd = 1,
  col = "gray40"
)

lines(
  grid$mil_eco_own_log_lag1,
  p[, "upr"],
  lty = "dashed",
  lwd = 1,
  col = "gray40"
)

rug(
  merge_data$mil_eco_own_log_lag1,
  col = "gray50"
)


## Use Cook's Distance to identify influential outliers in model 3
# Calculate Cook's distance
cooks_d <- cooks.distance(m3)
# Identify rows used in M3
model_rows <- as.integer(rownames(model.frame(m3)))
# Create diagnostic dataset
diagnostics <- merge_data[model_rows, ] %>%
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
  theme_minimal() +
  theme(
    plot.title = element_text(size = 9, face = "bold", hjust = 0.5)
  )

# calculate country-clustered standard errors
library(lmtest)
library(sandwich)
coeftest(m3, vcov = vcovCL(m3, cluster = ~ country_code,
                           data = merge_data))

# compare initial and clustered SEs
# Conventional OLS results
summary(m3)
# Country-clustered results
coeftest(
  m3,
  vcov = vcovCL(m3, cluster = ~ country_code, data = merge_data)
)
# Make a professional table for country-clustered SE test
library(stargazer)
ols_se <- sqrt(diag(vcov(m3)))
cluster_se <- sqrt(diag(
  vcovCL(m3, cluster = ~ country_code, data = merge_data)
))
stargazer(
  m3, m3,
  type = "latex",
  title = "OLS and Country-Clustered Standard Errors",
  column.labels = c("OLS", "Country-Clustered SE"),
  dep.var.labels = "Primary Completion Rate",
  covariate.labels = c(
    "Log Military Economic Ownership (t-1)",
    "GDP Growth (t-1)"
  ),
  se = list(ols_se, cluster_se),
  omit = c("Intercept", "factor\\(country\\)", "factor\\(year\\)"),  
  digits = 3,
  star.cutoffs = c(0.10, 0.05, 0.01),
  add.lines = list(
    c("Country and Year Fixed Effects", "Yes", "Yes"),
    c("Standard Errors", "Conventional", "Country-Clustered")
  ),
  omit.stat = c("f", "ser"),
  notes = "Standard errors in parentheses. Standard errors in Column (2) are clustered by country.",
  float = FALSE, out = "country_cluster_se.tex")
)

#### Perform a sensitivity test for model 3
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
diagnostics <- merge_data[model_rows, ] %>%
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
    data = merge_data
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

# Make a professional comparison table
library(stargazer)
stargazer(
  comparison,
  type = "latex",
  summary = FALSE,
  title = "Robustness Check: Excluding Influential Observations",
  label = "tab:influential_obs",
  rownames = FALSE,
  column.labels = NULL,
  covariate.labels = NULL,
  digits = 3,
  header = FALSE,
  column.sep.width = "8pt",
  notes = c(
    "Clustered standard errors are reported in parentheses.",
    "P-values are reported in the final column."
  ),
  notes.align = "l",
  notes.append = FALSE,
  float = TRUE,
  out = "influential_observations.tex"
)


#### Identify outliers and plot
## Since there are several outliers, I only plot the 50 most extreme upper and lower-bound outliers for easy presentation
library(dplyr)
library(ggplot2)
library(ggrepel)
Q1 <- quantile(
  merge_data$mil_eco_own_std,
  0.25,
  na.rm = TRUE
)

Q3 <- quantile(
  merge_data$mil_eco_own_std,
  0.75,
  na.rm = TRUE
)

IQR_value <- IQR(
  merge_data$mil_eco_own_std,
  na.rm = TRUE
)

Lower_Bound <- Q1 - 1.5 * IQR_value
Upper_Bound <- Q3 + 1.5 * IQR_value

# Remove missing obs
plot_data <- merge_data %>%
  filter(
    !is.na(country),
    !is.na(year),
    !is.na(mil_eco_own_std)
  )

# Identify outliers
all_outliers <- plot_data %>%
  mutate(
    Country = country,
    Year = year,
    Military_Economic_Ownership = mil_eco_own_std,
    
    Outlier_Type = case_when(
      Military_Economic_Ownership > Upper_Bound ~
        "Upper-bound outlier",
      
      Military_Economic_Ownership < Lower_Bound ~
        "Lower-bound outlier",
      
      TRUE ~ NA_character_
    ),
    
    Outlier_Distance = case_when(
      Outlier_Type == "Upper-bound outlier" ~
        Military_Economic_Ownership - Upper_Bound,
      
      Outlier_Type == "Lower-bound outlier" ~
        Lower_Bound - Military_Economic_Ownership,
      
      TRUE ~ NA_real_
    )
  ) %>%
  filter(!is.na(Outlier_Type))

# Select 50 most extreme outliers
top50_outliers <- all_outliers %>%
  group_by(Outlier_Type) %>%
  slice_max(
    order_by = Outlier_Distance,
    n = 50,
    with_ties = FALSE
  ) %>%
  ungroup()

cat(
  "Total upper-bound outliers:",
  sum(all_outliers$Outlier_Type == "Upper-bound outlier"),
  "\n"
)

cat(
  "Total lower-bound outliers:",
  sum(all_outliers$Outlier_Type == "Lower-bound outlier"),
  "\n"
)

cat(
  "Total outliers:",
  nrow(all_outliers),
  "\n"
)

cat(
  "Labeled upper-bound outliers:",
  sum(top50_outliers$Outlier_Type == "Upper-bound outlier"),
  "\n"
)

cat(
  "Labeled lower-bound outliers:",
  sum(top50_outliers$Outlier_Type == "Lower-bound outlier"),
  "\n"
)

cat(
  "Total labeled observations:",
  nrow(top50_outliers),
  "\n"
)

# Make a plot
outlier_plot <- ggplot() +
  
  geom_point(
    data = plot_data,
    aes(
      x = year,
      y = mil_eco_own_std
    ),
    color = "grey75",
    alpha = 0.25,
    size = 0.6
  ) +
  
  geom_point(
    data = all_outliers,
    aes(
      x = Year,
      y = Military_Economic_Ownership,
      color = Outlier_Type
    ),
    size = 1.3,
    alpha = 0.9
  ) +
  
  geom_text_repel(
    data = top50_outliers,
    aes(
      x = Year,
      y = Military_Economic_Ownership,
      label = paste0(Country, " (", Year, ")"),
      color = Outlier_Type
    ),
    size = 1.5,
    fontface = "bold",
    
    box.padding = 0.3,
    point.padding = 0.15,
    force = 2,
    force_pull = 0.5,
    max.overlaps = Inf,
    max.iter = 10000,
    max.time = 10,
    
    min.segment.length = 0,
    segment.color = "grey65",
    segment.size = 0.15,
    
    seed = 123,
    show.legend = FALSE
  ) +
  
  scale_color_manual(
    name = "Outlier Type",
    values = c(
      "Upper-bound outlier" = "#007C83",
      "Lower-bound outlier" = "#A23B52"
    ),
    breaks = c(
      "Upper-bound outlier",
      "Lower-bound outlier"
    ),
    drop = FALSE
  ) +
  
  scale_x_continuous(
    breaks = seq(1990, 2018, by = 2),
    expand = expansion(mult = c(0.04, 0.06))
  ) +
  
  labs(
    title = "Upper and Lower-Bound Outliers in Military Economic Ownership",
    subtitle = "50 most extreme observations using 1.5 × IQR",
    x = "Year",
    y = "Standardized Military Economic Ownership"
  ) +
  
  theme_minimal(base_size = 9) +
  
  theme(
    plot.background = element_rect(
      fill = "white",
      color = NA
    ),
    
    panel.background = element_rect(
      fill = "#F1F1F3",
      color = NA
    ),
    
    panel.grid.major = element_line(
      color = "white",
      linewidth = 0.4
    ),
    
    panel.grid.minor = element_blank(),
    
    plot.title = element_text(
      hjust = 0.5,
      size = 8,
      face = "bold",
      color = "#333333"
    ),
    
    plot.subtitle = element_text(
      hjust = 0.5,
      size = 7,
      color = "grey40"
    ),
    
    axis.title = element_text(
      face = "bold",
      color = "#333333",
      size = 6
    ),
    
    axis.text = element_text(
      color = "#333333",
      size = 6
    ),
    
    axis.ticks = element_line(
      color = "grey60",
      linewidth = 0.3
    ),
    
    legend.position = "bottom",
    legend.title = element_text(
      face = "bold",
      size = 7
    ),
    legend.text = element_text(
      size = 6
    ),
    
    plot.margin = margin(
      t = 8,
      r = 12,
      b = 8,
      l = 8
    )
  )

# Display plot
print(outlier_plot)



##### Continue to lag IV to examine the length of the effect of military economic ownership
# Lag IV by 2 years: 
library(dplyr)
merge_data <- merge_data %>%
  arrange(country, year) %>%
  group_by(country) %>%
  mutate(
    mil_eco_own_log = log1p(mil_eco_own_std),
    mil_eco_own_log_lag2 = lag(mil_eco_own_log, 2),
    gdp_growth_lag2 = lag(gdp_growth, 2)
  ) %>%
  ungroup()

# Multivariate model: 2-year-lagged & logged IV, control 2-year lagged gdp growth, w/ fixed effects
m4 <- lm(primary_completion_rate ~ mil_eco_own_log_lag2 + gdp_growth_lag2 + factor(country) + factor(year), data = merge_data)
summary(m4) # very statistically significant, explain 87.83% of variation in primary completion rate
# Extract regression coefficient
beta <- coef(m4)["mil_eco_own_log_lag2"]
# Calculate percentage-point change from x to (x + 1)/ one-unit change
pp_change <- beta * log(2)
pp_change # 43.42 percentage points
# Plot residuals for regression 
plot(fitted(m4), resid(m4),
     main = "Residuals vs. Fitted Values (M4)",
     xlab = "Fitted Values",
     ylab = "Residuals",
     pch = 19)
abline(h = 0, col = "red", lty = 2)

# Lag IVs by 3 years: 
library(dplyr)
merge_data <- merge_data %>%
  arrange(country, year) %>%
  group_by(country) %>%
  mutate(
    mil_eco_own_log = log1p(mil_eco_own_std),
    mil_eco_own_log_lag3 = lag(mil_eco_own_log, 3),
    gdp_growth_lag3 = lag(gdp_growth, 3)
  ) %>%
  ungroup()

# Multivariate model: 3-year-lagged & logged IV, control 3-year-lagged gdp growth, w/ fixed effects
m5 <- lm(primary_completion_rate ~ mil_eco_own_log_lag3 + gdp_growth_lag3 + factor(country) + factor(year), data = merge_data)
summary(m5) # very statistically significant, explain 87.71% of variation in primary completion rate
# Extract regression coefficient
beta <- coef(m5)["mil_eco_own_log_lag3"]
# Calculate percentage-point change from x to (x + 1)/ one-unit change
pp_change <- beta * log(2)
pp_change # 31.11 percentage points
# Plot residuals for regression 
plot(fitted(m5), resid(m5),
     main = "Residuals vs. Fitted Values (M5)",
     xlab = "Fitted Values",
     ylab = "Residuals",
     pch = 19)
abline(h = 0, col = "red", lty = 2)

# Lag IV by 4 years: 
library(dplyr)
merge_data <- merge_data %>%
  arrange(country, year) %>%
  group_by(country) %>%
  mutate(
    mil_eco_own_log = log1p(mil_eco_own_std),
    mil_eco_own_log_lag4 = lag(mil_eco_own_log, 4),
    gdp_growth_lag4 = lag(gdp_growth, 4)
  ) %>%
  ungroup()

# Multivariate model: 4-year-lagged & logged IV, control 4-yr-lagged gdp growth, w/ fixed effects
m6 <- lm(primary_completion_rate ~ mil_eco_own_log_lag4 + gdp_growth_lag4 + factor(country) + factor(year), data = merge_data)
summary(m6) # surprisingly, still statistically significant, the model explains 87.65% of variation in primary completion rate

# Extract regression coefficient
beta <- coef(m6)["mil_eco_own_log_lag4"]
# Calculate percentage-point change from x to (x + 1)/ one-unit change
pp_change <- beta * log(2)
pp_change # 21.92 percentage points
# Plot residuals for regression 
plot(fitted(m6), resid(m6),
     main = "Residuals vs. Fitted Values (M6)",
     xlab = "Fitted Values",
     ylab = "Residuals",
     pch = 19)
abline(h = 0, col = "red", lty = 2)

## Print the coefficient, SE, & p-value for all lagged models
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
results_lag <- do.call(rbind, lapply(seq_along(models), function(i) {
  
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
# Comparison table for 4 lagged models
print(results_lag, digits = 4)

# Make one professional table for 4 lagged models
stargazer(
  results_lag,
  type = "latex",
  summary = FALSE,
  title = "Regression Results Across Different Lag Specifications",
  label = "tab:lag_results",
  rownames = FALSE,
  digits = 3,
  align = FALSE,
  header = FALSE,
  notes = c(
    "Standard errors are reported in parentheses.",
    "*** p < 0.01, ** p < 0.05, * p < 0.10."
  ),
  notes.align = "l",
  out = "lag_results.tex"
)

# Print one professional table for models 1-6
library(stargazer)
stargazer(m1, m2, m3, m4, m5, m6,
          dep.var.labels = "Primary Completion Rate",
          column.labels = c("Model 1", "Model 2", "Model 3", "Model 4", "Model 5", "Model 6"),
          covariate.labels = c("Log Military Economic Ownership (t-1)", "GDP Growth (t-1)",
                               "Log Military Economic Ownership (t-2)", "GDP Growth (t-2)",
                               "Log Military Economic Ownership (t-3)", "GDP Growth (t-3)",
                               "Log Military Economic Ownership (t-4)", "GDP Growth (t-4)"),
          omit = c("factor\\(country\\)", "factor\\(year\\)"),
          add.lines = list(
            c("Country and Year Fixed Effects",
              "No", "No", "Yes", "Yes", "Yes", "Yes")
          ),
          type="latex", float = FALSE, out="regression_table_m16.tex")

#### Create a CI plot for coefficients of all lagged models with DV: primary completion rate
library(dplyr)
library(ggplot2)
models_lag <- list(m1, m2, m3, m4, m5, m6)
iv_names <- c(
  "mil_eco_own_log_lag1",
  "mil_eco_own_log_lag1",
  "mil_eco_own_log_lag1",
  "mil_eco_own_log_lag2",
  "mil_eco_own_log_lag3",
  "mil_eco_own_log_lag4"
)

results_lag <- bind_rows(
  lapply(1:6, function(i) {
    
    coef_table <- summary(models_lag[[i]])$coefficients
    
    beta <- coef_table[iv_names[i], "Estimate"]
    se <- coef_table[iv_names[i], "Std. Error"]
    
    data.frame(
      Lag = i,
      Coefficient = beta,
      SE = se,
      Lower = beta - 1.96 * se,
      Upper = beta + 1.96 * se
    )
  })
)

# Make the CI plot
ggplot(results_lag, aes(x = Lag, y = Coefficient)) +
  # Zero reference line
  geom_hline(
    yintercept = 0,
    linetype = "dashed",
    color = "#929292",
    linewidth = 0.8
  ) +
  
  # 95% confidence intervals
  geom_errorbar(
    aes(ymin = Lower, ymax = Upper),
    width = 0.12,
    color = "#88769D",
    linewidth = 1.1
  ) +
  
  # Coefficient trend line
  geom_line(
    color = "#594568",
    linewidth = 1.4
  ) +
  
  # Coefficient points
  geom_point(
    color = "#594568",
    fill = "#B9A9C9",
    size = 4,
    shape = 21,
    stroke = 1.2
  ) +
  
  # Coefficient labels
  geom_text(
    aes(label = sprintf("%.2f", Coefficient)),
    vjust = 1.8,
    size = 3.8,
    color = "#594568",
    fontface = "bold"
  ) +
  
  # X-axis
  scale_x_continuous(
    breaks = 1:6,
    labels = c(
      "Lag 1",
      "Lag 1\n(+ Growth)",
      "Lag 1\n(+ FE)",
      "Lag 2",
      "Lag 3",
      "Lag 4"
    )
  ) +
  
  labs(
    title = "Dynamic Effects of Military Economic Ownership\non Primary Completion Rate",
    x = "Lagged Military Economic Ownership (Years)",
    y = "Coefficient on Primary Completion Rate"
  ) +
  
  theme_minimal(base_size = 13) +
  
  theme(
    # White background for title, subtitle and margins
    plot.background = element_rect(
      fill = "white",
      color = NA
    ),
    
    # Gray background ONLY for plotting panel
    panel.background = element_rect(
      fill = "#E9EAEC",
      color = NA
    ),
    
    plot.margin = margin(
      t = 15, r = 15, b = 15, l = 15
    ),
    
    panel.grid.major = element_line(
      color = "white",
      linewidth = 0.8
    ),
    panel.grid.minor = element_blank(),
    
    plot.title = element_text(
      hjust = 0.5,
      size = 14,
      face = "bold",
      color = "#594568"
    ),
    plot.subtitle = element_text(
      hjust = 0.5,
      size = 11,
      color = "#68636D"
    ),
    axis.title = element_text(
      face = "bold",
      color = "#333333"
    ),
    axis.text = element_text(
      color = "#333333",
      size = 10
    ),
    axis.ticks = element_line(
      color = "#929292"
    ),
    plot.title.position = "plot"
  )


## Make a 95% CI plot using country-clustered SEs for models 1–6
library(dplyr)
library(ggplot2)
library(lmtest)
library(sandwich)

# Define models
models_lag <- list(
  "Lag 1" = m1,
  "Lag 1 (+ Growth)" = m2,
  "Lag 1 (+ Growth + FE)" = m3,
  "Lag 2 (+ Growth + FE)" = m4,
  "Lag 3 (+ Growth + FE)" = m5,
  "Lag 4 (+ Growth + FE)" = m6
)

# Corresponding military economic ownership variables
lag_vars <- c(
  "mil_eco_own_log_lag1",
  "mil_eco_own_log_lag1",
  "mil_eco_own_log_lag1",
  "mil_eco_own_log_lag2",
  "mil_eco_own_log_lag3",
  "mil_eco_own_log_lag4"
)

# Extract clustered SEs and 95% CIs
results_clustered <- do.call(rbind, lapply(seq_along(models_lag), function(i) {
  
  original_model <- models_lag[[i]]
  term <- lag_vars[i]
  
  # Match observations used in the original model
  model_rows <- match(
    rownames(model.frame(original_model)),
    rownames(merge_data)
  )
  
  if (anyNA(model_rows)) {
    stop("Cannot match model observations to revised_data. Check row names.")
  }
  
  # Recover corresponding observations
  d <- merge_data[model_rows, , drop = FALSE]
  
  # Remove missing country identifiers
  valid <- !is.na(d$country) &
    trimws(as.character(d$country)) != ""
  
  d <- d[valid, , drop = FALSE]
  
  if (nrow(d) == 0) {
    stop(paste("No valid observations for", names(models_lag)[i]))
  }
  
  # Refit the original model on the matched sample
  # Refit the original model
  model <- lm(formula(original_model), data = d)
  
  # Match country identifiers to observations retained by lm()
  model_rows_refit <- match(
    rownames(model.frame(model)),
    rownames(d)
  )
  
  if (anyNA(model_rows_refit)) {
    stop("Cannot match country identifiers to model observations.")
  }
  
  # Recover correctly aligned country identifiers
  cluster <- d$country[model_rows_refit]
  
  # Country-clustered variance-covariance matrix
  vc <- vcovCL(
    model,
    cluster = cluster,
    type = "HC1"
  )
  
  # Number of country clusters
  G <- length(unique(cluster))
  
  # Clustered coefficient test
  clustered <- coeftest(
    model,
    vcov. = vc,
    df = G - 1
  )
  
  # Extract coefficient and clustered SE
  estimate <- clustered[term, "Estimate"]
  se <- clustered[term, "Std. Error"]
  
  # 95% CI using G - 1 degrees of freedom
  critical_value <- qt(0.975, df = G - 1)
  
  data.frame(
    Lag = i,
    Model = names(models_lag)[i],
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

# Create coefficient plot
p <- ggplot(results_clustered, aes(x = Lag, y = Coefficient)) +
  
  # Zero reference line
  geom_hline(
    yintercept = 0,
    linetype = "dashed",
    color = "#A3AAA7",
    linewidth = 0.7
  ) +
  
  # 95% country-clustered confidence intervals
  geom_errorbar(
    aes(ymin = Lower, ymax = Upper),
    width = 0.12,
    color = "#6D9B91",
    linewidth = 1.1
  ) +
  
  # Coefficient line
  geom_line(
    color = "#356B68",
    linewidth = 1.5
  ) +
  
  # Coefficient points
  geom_point(
    color = "#356B68",
    fill = "#A8C9BE",
    size = 4,
    shape = 21,
    stroke = 1.2
  ) +
  
  # Coefficient labels
  geom_text(
    aes(label = sprintf("%.2f", Coefficient)),
    vjust = 1.8,
    size = 3.5,
    color = "#285653",
    fontface = "bold"
  ) +
  
  # X-axis
  scale_x_continuous(
    breaks = 1:6,
    labels = c(
      "Lag 1",
      "Lag 1\n(+ Growth)",
      "Lag 1\n(+ FE)",
      "Lag 2",
      "Lag 3",
      "Lag 4"
    )
  ) +
  
  # Y-axis
  scale_y_continuous(
    breaks = scales::breaks_pretty(n = 5)
  ) +
  
  # Titles and labels
  labs(
    title = paste0("Dynamic Effects of Military Economic Ownership\non Primary Completion Rate"
    ),
    x = "Lagged Military Economic Ownership (Years)",
    y = "Coefficient on Primary Completion Rate"
  ) +
  
  # Theme
  theme_classic(base_size = 13) +
  
  theme(
    plot.background = element_rect(
      fill = "white",
      color = NA
    ),
    panel.background = element_rect(
      fill = "#F0F3F1",
      color = NA
    ),
    plot.title = element_text(
      hjust = 0.5,
      size = 14,
      face = "bold",
      color = "#285653",
      lineheight = 1.2
    ),
    axis.title = element_text(
      face = "bold",
      color = "#333333"
    ),
    axis.text = element_text(
      color = "#333333"
    ),
    axis.line = element_line(
      color = "#899895"
    ),
    panel.grid.minor = element_line(
      color = "#DCE5E1",
      linewidth = 0.4
    ),
    plot.margin = margin(15, 15, 15, 15)
  )

# Display plot
print(p)


##### Regarding the dependent variable of total factor productivity, I perform 2 models
#### Multivariate model: 1-yr lagged & logged mil eco ownership and total factor productivity, control 1-yr lagged & logged GDP per capita
m1 <- lm(total_factor_productivity ~ mil_eco_own_log_lag1 + gdp_pc_log_lag1 + gdp_growth_lag1, data = merge_data)
summary(m1)

# Extract regression coefficient for 1 year-lagged log of GDP per capita
beta <- coef(m1)["gdp_pc_log_lag1"]
# Calculate percentage-point change
pp_change_gdppc <- beta * log(1.01)
pp_change_gdppc # 0.004 percentage points

# Plot residuals for regression 
plot(fitted(m1), resid(m1),
     main = "Residuals vs. Fitted Values (M1)",
     xlab = "Fitted Values",
     ylab = "Residuals",
     pch = 19)
abline(h = 0, col = "red", lty = 2)

### Lag IVs by 2 years before running multivariate with total factor productivity
library(dplyr)
merge_data <- merge_data %>%
  arrange(country, year) %>%
  group_by(country) %>%
  mutate(
    mil_eco_own_log = log1p(mil_eco_own_std),
    mil_eco_own_log_lag2 = lag(mil_eco_own_log, 2),
    gdp_pc_log_lag2 = lag(gdp_pc_log, 2)
  ) %>%
  ungroup()

## Multivariate model: 2-yr-lagged & logged mil eco ownership and total factor productivity, control 2-yr-lagged & logged GDP per capita, w/ fixed effects
m2 <- lm(total_factor_productivity ~ mil_eco_own_log_lag2 + gdp_pc_log_lag2 + gdp_growth_lag2 + factor(country) + factor(year), data = merge_data)
summary(m2) # only gdp pc is significant

# Extract regression coefficient for 2 year-lagged log of GDP per capita
beta <- coef(m2)["gdp_pc_log_lag2"]
# Calculate percentage-point change
pp_change_gdppc <- beta * log(1.01)
pp_change_gdppc # 0.02 percentage points

# Plot residuals for regression 
plot(fitted(m2), resid(m2),
     main = "Residuals vs. Fitted Values (M2)",
     xlab = "Fitted Values",
     ylab = "Residuals",
     pch = 19)
abline(h = 0, col = "red", lty = 2)

##### Print one professional table 2 models, relabel variable names
library(stargazer)
stargazer(m1, m2,
          dep.var.labels = "Total Factor Productivity",
          column.labels = c("Model 1", "Model 2"),
          column.separate = c(1, 1),
          covariate.labels = c(
            "Log Military Economic Ownership (t-1)",
            "Log GDP Per Capita (t-1)",
            "GDP Growth (t-1)",
            "Log Military Economic Ownership (t-2)",
            "Log GDP Per Capita (t-2)",
            "GDP Growth (t-2)"
          ),
          omit = c("factor\\(country\\)", "factor\\(year\\)"),
          add.lines = list(
            c("Country and Year Fixed Effects",
              "No", "Yes")
          ),
          type="latex", float = FALSE, out="regression_table_m713.tex")

## Create a CI plot for coefficients of all lagged models with DV: total factor productivity
library(ggplot2)
# Store models 1,2
models_lag <- list(
  "Lag 1" = m1,
  "Lag 2" = m2
)

lag_vars <- c(
  "mil_eco_own_log_lag1",
  "mil_eco_own_log_lag2"
)

# Extract estimates and 95% confidence intervals
results_lag <- do.call(rbind, lapply(seq_along(models_lag), function(i) {
  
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
    Model = names(models_lag)[i],
    Coefficient = estimate,
    SE = se,
    Lower = estimate - critical_value * se,
    Upper = estimate + critical_value * se,
    P_value = coef_table[term, "Pr(>|t|)"],
    N = nobs(model)
  )
}))

print(results_lag)

# Make coefficient plot with 95% CIs 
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
  
  labs( title = "Dynamic Effects of Military Economic Ownership on\nTotal Factor Productivity (TFP)",
    x = "Lagged Military Economic Ownership (Years)",
    y = "Coefficient on Total Factor Productivity (TFP)",
  ) +
  theme(
    plot.title = element_text(
      hjust = 0.5,
      size = 14,
      face = "bold",
      lineheight = 1.2
    )
  )
  
  # Professional academic theme
  theme_classic() +
  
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
  "Lag 1" = m1,
  "Lag 2" = m2
)
lag_vars <- paste0("mil_eco_own_log_lag", 1:2)
# compute SEs and CIs
results_clustered <- do.call(rbind, lapply(1:2, function(i) {
  
  original_model <- models_lag[[i]]
  term <- lag_vars[i]
  
  # Identify observations used in the original model
  model_rows <- match(
    rownames(model.frame(original_model)),
    rownames(merge_data)
  )
  
  if (anyNA(model_rows)) {
    stop("Cannot match model observations to revised_data. Check row names.")
  }
  
  # Recover the corresponding country identifiers
  d <- merge_data[model_rows, , drop = FALSE]
  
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
    minor_breaks = seq(1.5, 6.5, by = 0.5),
    labels = paste0("Lag ", 1:7)
  ) +
  
  scale_y_continuous(
    breaks = scales::breaks_pretty(n = 5),
    minor_breaks = function(limits) {
      major <- scales::breaks_pretty(n = 5)(limits)
      (major[-1] + major[-length(major)]) / 2
    }
  ) +
  
  labs(
    title = "Dynamic Effects of Military Economic Ownership on\nTotal Factor Productivity (TFP)",
    x = "Lagged Military Economic Ownership (Years)",
    y = "Coefficient on Total Factor Productivity"
  ) +
  
  theme_classic(base_size = 13) +
  
  theme(
    panel.background = element_rect(
      fill = "#F2F2F2",
      color = NA
    ),
    panel.grid.minor = element_line(
      color = "white",
      linewidth = 0.4
    ),
    plot.title = element_text(
        hjust = 0.5,
        size = 14,
        face = "bold", 
        color = "#762D43",
        lineheight = 1.2
    ),
    axis.title = element_text(
      face = "bold", color = "#333333"
    ),
    axis.text = element_text(color = "#333333"),
    axis.line = element_line(color = "#8C777C"),
    panel.grid = element_blank()
  )
