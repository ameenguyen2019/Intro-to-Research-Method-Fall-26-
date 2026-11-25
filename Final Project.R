############# Final Project ###############
setwd("~/Dropbox/My Mac (Apple’s MacBook Air)/Desktop/Purdue/Fall 2026/PS Methodology/Final project/Final dataset/GDP growth")

## Load World Bank dataset on gpd growth
growth.wb <- read.csv(
  "~/Dropbox/My Mac (Apple’s MacBook Air)/Desktop/Purdue/Fall 2026/PS Methodology/Final project/Final dataset/GDP growth/API_NY.GDP.MKTP.KD.ZG_DS2_en_csv_v2_60678.csv",
  skip = 4,
  header = TRUE
)  # skip first 4 metadata rows

View(growth.wb)

## Load World Bank dataset on investment in public education
investment.wb <- read.csv("~/Dropbox/My Mac (Apple’s MacBook Air)/Desktop/Purdue/Fall 2026/PS Methodology/Final project/Final dataset/Public investment in edu/API_SE.PRM.CMPT.FE.ZS_DS2_en_csv_v2_74937.csv",
                          skip = 4,
                          header = TRUE)
View(investment.wb)

## Load World Bank dataset on productivity
library(readxl)
productivity.wb <- read_excel("~/Dropbox/My Mac (Apple’s MacBook Air)/Desktop/Purdue/Fall 2026/PS Methodology/Final project/Final dataset/Productivity/GlobalProductivityAggregateDatabase.xlsx", sheet = "dtfp")
View(productivity.wb)

#### Merge 3 datasets together for DV measures
library(dplyr)
library(tidyr)

## Reshape productivity dataset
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

## Reshape investment dataset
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

## Reshape growth dataset
growth_long <- growth.wb %>%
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
# check the result 
head(growth_long)
tail(growth_long)
View(growth_long)

# Rename vars before merging
productivity_long <- productivity_long %>%
  rename(total_factor_productivity = `total factor productivity`)

investment_long <- investment_long %>%
  rename(primary_completion_rate = `primary completion rate`)

growth_long <- growth_long %>%
  rename(gdp_growth = `gdp growth`)

# Merge 3 datasets together
library(dplyr)
final_data <- productivity_long %>%
  full_join(
    investment_long %>%
      select(country_code, year, primary_completion_rate),
    by = c("country_code", "year")
  ) %>%
  full_join(
    growth_long %>%
      select(country_code, year, gdp_growth),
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
dim(merge_data) # 17,556 observations

# check missing values
colSums(is.na(merge_data))

# check the distribution of total factor productivity
summary(merge_data$total_factor_productivity) # slightly left-skewed
# to decide whether need to log, check its distribution
hist(merge_data$total_factor_productivity, freq = FALSE,
     xlab = "Total factor productivity",
     col = "blue",
     main = "Distribution of total factor productivity")
# the distribution is symmetrical, not need to log

# check the distribution of primary completion rate
summary(merge_data$primary_completion_rate) # left-skewed
# to decide whether need to log, check its distribution
hist(merge_data$primary_completion_rate, freq = FALSE,
     xlab = "Primary completion rate",
     col = "orange",
     main = "Distribution of primary completion rate")
# the distribution is fairly symmetrical despite a longer tail toward the left, 
# not need to log

# check the distribution of gdp growth
summary(merge_data$gdp_growth) # slightly left-skewed
# to decide whether need to log, check its distribution
hist(merge_data$gdp_growth, freq = FALSE,
     xlab = "GDP growth",
     col = "red",
     main = "Distribution of GDP growth")
# the distribution is fairly symmetrical, not need to log

#### Data cleaning for MIITE



### Run bivariate & multivariate w/ fixed effects models
