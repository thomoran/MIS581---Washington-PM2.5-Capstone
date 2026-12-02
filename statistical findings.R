#####HYPOTHESIS 1: SEASONAL DIFFERENCES

install.packages(c(
  "tidyverse",
  "lubridate",
  "lme4",
  "lmerTest",
  "emmeans",
  "performance",
  "DHARMa"
))

library(tidyverse)
library(lubridate)
library(lme4)
library(lmerTest)
library(emmeans)
library(performance)
library(DHARMa)

#Import the combined EPA dataset
df <- read_csv("C:/Users/grady/OneDrive/Documents/School/Capstone/Data/combined_output.csv")
# Check the data
glimpse(df)

#Preparing variables
df <- df %>%
  mutate(
    Date = as.Date(Date),
    
    #Extract year and month
    Year = year(Date),
    Month = month(Date),
    
    #Create meteorological seasons
    Season = case_when(
      Month %in% c(12, 1, 2) ~ "Winter",
      Month %in% c(3, 4, 5) ~ "Spring",
      Month %in% c(6, 7, 8) ~ "Summer",
      Month %in% c(9, 10, 11) ~ "Fall"
    ),
    
    #Establish season order
    Season = factor(
      Season,
      levels = c("Winter", "Spring", "Summer", "Fall")
    ),
    
    #Treat year as a category for seasonal and county models
    Year_Factor = factor(Year),
    
    #Create a unique monitoring-unit identifier
    Site_POC = interaction(
      `Site ID`, POC,
      drop = TRUE
    ),
    
    #Center year for easier interpretation in trend model
    Year_Centered = Year - 2020
  )

# Keep records with the variables needed for the models
model_df <- df %>%
  filter(
    !is.na(`Daily Mean PM2.5 Concentration`),
    !is.na(Season),
    !is.na(Year),
    !is.na(County),
    !is.na(Site_POC)
  ) %>%
  mutate(
    County = factor(County)
  )

#Review the prepared data
summary(model_df$`Daily Mean PM2.5 Concentration`)
table(model_df$Season)
table(model_df$Year)
n_distinct(model_df$Site_POC)


library(tidyverse)
library(lubridate)

#Ran into an error processing dates into correct format. 
model_df <- df %>%
  mutate(
    Date = as.Date(Date, format = "%m/%d/%Y"),
    Year = year(Date),
    Month = month(Date),
    Season = case_when(
      Month %in% c(12, 1, 2) ~ "Winter",
      Month %in% c(3, 4, 5) ~ "Spring",
      Month %in% c(6, 7, 8) ~ "Summer",
      Month %in% c(9, 10, 11) ~ "Fall"
    ),
    Season = factor(
      Season,
      levels = c("Spring", "Summer", "Fall", "Winter")
    ),
    Year_Factor = factor(Year),
    Year_Centered = Year - 2020,
    Site_POC = interaction(`Site ID`, POC, drop = TRUE)
  ) %>%
  filter(
    !is.na(Date),
    !is.na(`Daily Mean PM2.5 Concentration`),
    !is.na(County),
    !is.na(Season),
    !is.na(Site_POC)
  ) %>%
  mutate(
    County = factor(County)
  )

# Confirm date conversion and variable types
glimpse(model_df)

# Check the number of observations retained
nrow(model_df)

# Check the date range
range(model_df$Date)

# Check the number of monitoring units
n_distinct(model_df$Site_POC)

# Check the number of counties
n_distinct(model_df$County)

# Check observations by season
count(model_df, Season)

# Check observations by year
count(model_df, Year)

# Check PM2.5 summary statistics
summary(model_df$`Daily Mean PM2.5 Concentration`)


library(tidyverse)
library(lubridate)
#Rebuilding model_df due to incorrect date formatting
model_df <- df %>%
  mutate(
    Date = mdy(Date),
    Year = year(Date),
    Month = month(Date),
    Season = case_when(
      Month %in% c(12, 1, 2) ~ "Winter",
      Month %in% c(3, 4, 5) ~ "Spring",
      Month %in% c(6, 7, 8) ~ "Summer",
      Month %in% c(9, 10, 11) ~ "Fall"
    ),
    Season = factor(
      Season,
      levels = c("Spring", "Summer", "Fall", "Winter")
    ),
    Year_Factor = factor(Year),
    Year_Centered = Year - 2020,
    Site_POC = interaction(`Site ID`, POC, drop = TRUE)
  ) %>%
  filter(
    !is.na(Date),
    !is.na(`Daily Mean PM2.5 Concentration`),
    !is.na(County),
    !is.na(Season),
    !is.na(Site_POC)
  ) %>%
  mutate(County = factor(County))

# Date range
range(model_df$Date)

# Year range
range(model_df$Year)

# Number of observations
nrow(model_df)

# Observations by year
count(model_df, Year)

# Observations by season
count(model_df, Season)

# Centered year range
range(model_df$Year_Centered)

# Check the original Date column in df
head(df$Date, 15)

# Check the data type
class(df$Date)

# Check several dates from throughout the dataset
tail(df$Date, 15)

# Check the first few unique date values
head(unique(df$Date), 20)

range(df$`Daily Mean PM2.5 Concentration`, na.rm = TRUE)

nrow(df)

#Re-importing CSV
df_old <- df

df <- read_csv(
  file.choose(),
  col_types = cols(
    Date = col_character()
  )
)
head(df$Date, 10)

class(df$Date)

tail(df$Date, 10)

nrow(df)
#Ran once more to fix date formatting. 
model_df <- df %>%
  mutate(
    Date = mdy(Date),
    Year = year(Date),
    Month = month(Date),
    Season = case_when(
      Month %in% c(12, 1, 2) ~ "Winter",
      Month %in% c(3, 4, 5) ~ "Spring",
      Month %in% c(6, 7, 8) ~ "Summer",
      Month %in% c(9, 10, 11) ~ "Fall"
    ),
    Season = factor(
      Season,
      levels = c("Spring", "Summer", "Fall", "Winter")
    ),
    Year_Factor = factor(Year),
    Year_Centered = Year - 2020,
    Site_POC = interaction(`Site ID`, POC, drop = TRUE)
  ) %>%
  filter(
    !is.na(Date),
    !is.na(`Daily Mean PM2.5 Concentration`),
    !is.na(County),
    !is.na(Season),
    !is.na(Site_POC)
  ) %>%
  mutate(County = factor(County))

#Date range
range(model_df$Date)

# ear range
range(model_df$Year)

#Number of observations
nrow(model_df)

#Monitoring units
n_distinct(model_df$Site_POC)

#Counties
n_distinct(model_df$County)

#Observations by year
count(model_df, Year)

#Observations by season
count(model_df, Season)

#Centered year range
range(model_df$Year_Centered)

#PM2.5 summary
summary(model_df$`Daily Mean PM2.5 Concentration`)

model_season <- lmer(
  `Daily Mean PM2.5 Concentration` ~
    Season + Year_Factor + (1 | Site_POC),
  data = model_df,
  REML = FALSE
)

model_season_reduced <- lmer(
  `Daily Mean PM2.5 Concentration` ~
    Year_Factor + (1 | Site_POC),
  data = model_df,
  REML = FALSE
)

anova(model_season_reduced, model_season)

install.packages("ggplot2")
install.packages("performance")
library(performance)




#Estimated seasonal means
season_means <- emmeans(model_season, ~ Season)

season_means

#Pairwise seasonal comparisons
pairs(season_means, adjust = "tukey")

#Model summary
summary(model_season)

#Check for singular fit
isSingular(model_season)

# Model diagnostics
check_model(model_season)
library(dplyr)     # Best if you are also using data manipulation functions
library(tidyverse) # Loads dplyr, magrittr, ggplot2, and other core packages
library(magrittr)  # Lightweight option if you only need the pipe operator


#Sensitivity A: Set negative readings to zero
model_df_zero <- model_df %>%
  mutate(
    PM25_Adjusted = pmax(
      `Daily Mean PM2.5 Concentration`,
      0
    )
  )

#Sensitivity B: Exclude readings above 100
model_df_no_extremes <- model_df %>%
  filter(
    `Daily Mean PM2.5 Concentration` <= 100
  )

#Sensitivity A
model_season_zero <- lmer(
  PM25_Adjusted ~ Season + Year_Factor +
    (1 | Site_POC),
  data = model_df_zero,
  REML = FALSE
)

#Sensitivity B
model_season_no_extremes <- lmer(
  `Daily Mean PM2.5 Concentration` ~
    Season + Year_Factor + (1 | Site_POC),
  data = model_df_no_extremes,
  REML = FALSE
)

#Original model
anova(
  update(model_season, . ~ . - Season),
  model_season
)

#Negative values set to zero
anova(
  update(model_season_zero, . ~ . - Season),
  model_season_zero
)

# Values above 100 excluded
anova(
  update(model_season_no_extremes, . ~ . - Season),
  model_season_no_extremes
)

emmeans(model_season, ~ Season)

emmeans(model_season_zero, ~ Season)

emmeans(model_season_no_extremes, ~ Season)

# Negative values set to zero
pairs(
  emmeans(model_season_zero, ~ Season),
  adjust = "tukey"
)

# Values above 100 excluded
pairs(
  emmeans(model_season_no_extremes, ~ Season),
  adjust = "tukey"
)

# Number of observations above 100
sum(
  model_df$`Daily Mean PM2.5 Concentration` > 100
)

# Number of negative observations
sum(
  model_df$`Daily Mean PM2.5 Concentration` < 0
)

#Observations remaining after excluding values above 100
nrow(model_df_no_extremes)

####HYPOTHESIS 2: COUNTY DIFFERENCES
model_county <- lmer(
  `Daily Mean PM2.5 Concentration` ~
    County + Season + Year_Factor +
    (1 | Site_POC),
  data = model_df,
  REML = FALSE
)

model_county_reduced <- lmer(
  `Daily Mean PM2.5 Concentration` ~
    Season + Year_Factor +
    (1 | Site_POC),
  data = model_df,
  REML = FALSE
)

anova(model_county_reduced, model_county)

county_means <- emmeans(model_county, ~ County)

county_means

county_means_df <- as.data.frame(county_means) %>%
  arrange(desc(emmean))

county_means_df

summary(model_county)

isSingular(model_county)

check_model(model_county)

county_pairs <- pairs(
  county_means,
  adjust = "tukey"
)

county_pairs_df <- as.data.frame(county_pairs)

#Display only statistically significant comparisons
significant_county_pairs <- county_pairs_df %>%
  filter(p.value < 0.05) %>%
  arrange(p.value)

significant_county_pairs

#Set negative measurements to zero
model_county_zero <- lmer(
  PM25_Adjusted ~ County + Season + Year_Factor +
    (1 | Site_POC),
  data = model_df_zero,
  REML = FALSE
)

model_county_zero_reduced <- lmer(
  PM25_Adjusted ~ Season + Year_Factor +
    (1 | Site_POC),
  data = model_df_zero,
  REML = FALSE
)

anova(model_county_zero_reduced, model_county_zero)

#Exclude measurements above 100
model_county_no_extremes <- lmer(
  `Daily Mean PM2.5 Concentration` ~
    County + Season + Year_Factor +
    (1 | Site_POC),
  data = model_df_no_extremes,
  REML = FALSE
)

model_county_no_extremes_reduced <- lmer(
  `Daily Mean PM2.5 Concentration` ~
    Season + Year_Factor +
    (1 | Site_POC),
  data = model_df_no_extremes,
  REML = FALSE
)

anova(model_county_no_extremes_reduced, model_county_no_extremes)

#Fit trend model
model_trend <- lmer(
  `Daily Mean PM2.5 Concentration` ~
    Year_Centered + Season +
    (1 | Site_POC),
  data = model_df,
  REML = FALSE
)
summary(model_trend)

#Comparing full model with one that excludes year variable
model_trend_reduced <- lmer(
  `Daily Mean PM2.5 Concentration` ~
    Season + (1 | Site_POC),
  data = model_df,
  REML = FALSE
)

anova(model_trend_reduced, model_trend)

#Calculate confidence interval
confint(
  model_trend,
  parm = "Year_Centered",
  method = "Wald"
)


#Testing a log-transformed model to reduce influence of extreme values while allowing zero measurements

# Create a dataset for the log-transformed model
model_df_log <- model_df %>%
  mutate(
    PM25_Adjusted = pmax(
      `Daily Mean PM2.5 Concentration`,
      0
    ),
    PM25_Log = log1p(PM25_Adjusted)
  )

#Fit the seasonal mixed-effects model
model_season_log <- lmer(
  PM25_Log ~ Season + Year_Factor + (1 | Site_POC),
  data = model_df_log,
  REML = FALSE
)

#Test whether season improves the model
anova(
  update(model_season_log, . ~ . - Season),
  model_season_log
)

#Examine adjusted seasonal means
emmeans(model_season_log, ~ Season)

#Check model diagnostics
check_model(model_season_log)


#Tukey-adjusted seasonal comparisons
emmeans(
  model_season_log,
  pairwise ~ Season,
  adjust = "tukey"
)


#Fit log-transformed county model
model_county_log <- lmer(
  PM25_Log ~ County + Season + Year_Factor + (1 | Site_POC),
  data = model_df_log,
  REML = FALSE
)

#Test whether County improves the model
anova(
  update(model_county_log, . ~ . - County),
  model_county_log
)

#Obtain adjusted county means
emmeans(model_county_log, ~ County)

#Check model diagnostics
check_model(model_county_log)



#Original trend model
summary(model_trend)

#Negative values set to zero
model_trend_zero <- lmer(
  PM25_Adjusted ~ Year_Centered + Season + (1 | Site_POC),
  data = model_df_zero,
  REML = FALSE
)

summary(model_trend_zero)

#Measurements above 100 excluded
model_trend_no_extremes <- lmer(
  `Daily Mean PM2.5 Concentration` ~ Year_Centered + Season +
    (1 | Site_POC),
  data = model_df_no_extremes,
  REML = FALSE
)

summary(model_trend_no_extremes)

#Log-transformed outcome
model_trend_log <- lmer(
  PM25_Log ~ Year_Centered + Season + (1 | Site_POC),
  data = model_df_log,
  REML = FALSE
)

summary(model_trend_log)

#Identify monitoring units with data in all 11 years
library(dplyr)

site_year_counts <- model_df %>%
  group_by(Site_POC) %>%
  summarise(
    Years_Reported = n_distinct(Year),
    .groups = "drop"
  )

table(site_year_counts$Years_Reported)

#Create consistent site dataset
consistent_sites <- site_year_counts %>%
  filter(Years_Reported == 11) %>%
  select(Site_POC)

model_df_consistent <- model_df %>%
  semi_join(consistent_sites, by = "Site_POC")

#Check the results
nrow(model_df_consistent)

n_distinct(model_df_consistent$Site_POC)

table(model_df_consistent$Year)

#Fitting constistent site trend model
model_trend_consistent <- lmer(
  `Daily Mean PM2.5 Concentration` ~
    Year_Centered + Season +
    (1 | Site_POC),
  data = model_df_consistent,
  REML = FALSE
)

summary(model_trend_consistent)