# acs-language-demographics-dashboard
Interactive R Shiny dashboard analyzing demographic trends across 13 language communities using ACS Census data.

# U.S. Language Demographics Dashboard

Interactive R Shiny dashboard analyzing demographic trends across 13 non-English language communities in all 50 U.S. states using American Community Survey (ACS) data from 2009–2022.

## Key Features

Interactive choropleth mapping

Longitudinal trend analysis

State-level demographic comparisons

Margin-of-error visualization

Cross-year ACS data harmonization

## Technical Stack

R

Shiny

tidycensus

dplyr

ggplot2

leaflet

plotly

## Data Quality Validation

Identified and corrected a 2016 ACS Table B16001 variable-code restructuring that altered language group definitions across survey years. Implemented year-specific variable mappings to preserve longitudinal consistency and analytical accuracy.

## Running the Application

**Install required packages:**

install.packages(c(

"shiny", "tidyverse", "tidycensus", "sf", "tigris",

"leaflet", "ggplot2", "plotly", "scales", "RColorBrewer"

))

**Register a Census API key:**

library(tidycensus)

census_api_key("YOUR_API_KEY", install = TRUE)

**Run the app:**

shiny::runApp()
