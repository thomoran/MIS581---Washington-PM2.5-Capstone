# MIS581---Washington-PM2.5-Capstone
# Washington State PM2.5 Air Quality Analysis (2015–2025)

## Project Overview

This project examines fine particulate matter (PM2.5) concentrations across Washington State from 2015 through 2025 using regulatory air quality monitoring data published by the U.S. Environmental Protection Agency (EPA).

The primary objective is to evaluate how PM2.5 concentrations vary across seasons, years, and monitoring locations throughout Washington. Particular attention is given to seasonal differences and the geographic variation in measured air quality, including periods of elevated particulate matter associated with wildfire smoke.

Using R and statistical modeling techniques, this project explores historical air quality trends, identifies patterns in PM2.5 measurements, and evaluates whether observed differences across seasons and monitoring locations are statistically meaningful.

## Research Objectives

The project focuses on the following objectives:

- Examine historical PM2.5 concentrations across Washington State between 2015 and 2025.
- Identify seasonal differences in average PM2.5 concentrations.
- Evaluate variation in PM2.5 measurements across monitoring locations and counties.
- Assess the extent to which seasonal patterns and monitoring-site differences help explain observed PM2.5 concentrations.
- Investigate the robustness of findings through sensitivity analysis.

## Data Source

The analysis uses daily air quality measurements obtained from the EPA's Air Quality System (AQS).

**Source:** [EPA Outdoor Air Quality Data – Daily Data](https://www.epa.gov/outdoor-air-quality-data/download-daily-data)

**Geographic coverage:** Washington State, United States

**Time period:** January 1, 2015 – December 31, 2025

**Primary measurement:** Daily Mean PM2.5 Concentration (µg/m³)

Additional variables include:

- Daily AQI Value
- Date
- Monitoring Site ID
- Parameter Occurrence Code (POC)
- County
- Latitude and Longitude
- Monitoring and measurement metadata

The dataset contains approximately 246,806 observations before analytical filtering and preparation.

## Tools and Technologies

| Tool | Purpose |
|---|---|
| R | Data analysis and statistical modeling |
| RStudio | Development environment |
| tidyverse | Data cleaning and manipulation |
| ggplot2 | Data visualization |
| lme4 | Mixed-effects regression modeling |
| lubridate | Date conversion and seasonal classification |
| dplyr | Data aggregation and transformation |

## Analytical Methods

The project uses several analytical techniques to examine PM2.5 concentrations.

### 1. Data Cleaning and Preparation

The original EPA dataset was reviewed for missing values, duplicate observations, inconsistent data types, and unusual measurements. Date variables were converted, seasonal classifications were created, and monitoring-site identifiers were prepared for statistical analysis.

Unusually high and negative measurements were retained for review rather than automatically removed, allowing the analysis to account for potentially meaningful environmental events and measurement characteristics.

### 2. Exploratory Data Analysis

Descriptive statistics were calculated to examine the distribution of PM2.5 concentrations across the dataset.

Measures included:

- Mean
- Median
- Mode
- Standard deviation
- Minimum and maximum values
- Range

Visualizations were developed to compare seasonal and historical patterns and identify unusually high concentrations.

### 3. Seasonal Analysis

Observations were classified into four seasons: winter, spring, summer, and fall.

Seasonal comparisons were used to investigate whether PM2.5 concentrations differ throughout the year. This analysis is particularly relevant to Washington because wildfire smoke can contribute to elevated particulate matter concentrations during the summer and fall months.

### 4. Mixed-Effects Regression Modeling

Mixed-effects regression models were used to examine relationships between PM2.5 concentrations, seasonal classifications, and monitoring locations.

This approach accounts for the hierarchical structure of the dataset, where daily observations are associated with individual monitoring locations. Accounting for differences between monitoring sites helps distinguish statewide seasonal patterns from location-specific variation.

### 5. Sensitivity Analysis

Sensitivity analysis was used to evaluate whether the primary findings remained consistent under alternative analytical conditions, including consideration of monitoring sites with more consistent reporting histories.

This provides additional context regarding the reliability of the results and the potential influence of extreme observations and uneven monitoring coverage.

## Key Findings

The descriptive analysis identified several notable patterns:

- **Seasonal variation:** Fall had the highest average PM2.5 concentration among the four seasons, with a mean of approximately 8.71 µg/m³.
- **Spring concentrations:** Spring had the lowest seasonal average, approximately 4.07 µg/m³.
- **Elevated measurements:** The dataset included several exceptionally high PM2.5 readings, particularly during September 2020.
- **Geographic variation:** Differences across monitoring locations highlight the importance of considering local air quality conditions rather than relying exclusively on statewide averages.

Seasonal descriptive statistics:

| Season | Mean PM2.5 (µg/m³) | Median PM2.5 (µg/m³) |
|---|---:|---:|
| Fall | 8.71 | 5.4 |
| Spring | 4.07 | 3.5 |
| Summer | 6.94 | 4.3 |
| Winter | 6.66 | 5.3 |

These descriptive findings provide context for the project's regression analysis and hypothesis testing.


## Limitations

Several limitations should be considered when interpreting the findings:

- Regulatory monitoring stations are not evenly distributed throughout Washington State.
- Monitoring locations may have different reporting histories and observation counts.
- Extreme measurements can influence statewide averages and statistical estimates.
- The analysis relies on regulatory PM2.5 measurements and does not incorporate additional wildfire perimeter, satellite, or smoke plume datasets.
- Observational data can identify patterns and associations but cannot independently establish the source or cause of every elevated PM2.5 measurement.

## Reproducibility

The R scripts in this repository are intended to document the analytical workflow, from initial data preparation through statistical modeling and visualization.

To reproduce the analysis:

1. Download the Washington State daily PM2.5 dataset from the EPA Air Quality System or the 2015-2025 air data zip file provided.
2. Place the downloaded dataset in the appropriate data directory.
3. Open the project in RStudio.
4. Install the required R packages.
5. Run the scripts in numerical order.

Refer to the individual scripts and methodology documentation for additional details.

## Skills Demonstrated

This project demonstrates practical application of several business intelligence and data analytics skills:

- Data acquisition and preparation
- Data cleaning and validation
- Exploratory data analysis
- Descriptive and inferential statistics
- Mixed-effects regression modeling
- Hypothesis testing
- Sensitivity analysis
- Data visualization
- Statistical interpretation
- Analytical documentation and communication

## References

U.S. Environmental Protection Agency. (n.d.). *Outdoor air quality data*. https://www.epa.gov/outdoor-air-quality-data/download-daily-data

