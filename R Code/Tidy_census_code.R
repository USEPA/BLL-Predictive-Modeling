##Pulling optimal EBLL model predictive variables for all of the U.S., by census tract

#Load required libraries-------
library(tidyverse)
library(tidycensus)
library(sf)

#Load variables from 2016 ACS-5YR survey
v16 <- load_variables(2016, "acs5", cache = TRUE)

#Pull in the data---------
#List of state abbreviations in the U.S.
library(datasets)
states <- datasets::state.abb
states <- data.frame(states)

#Pull census tract data from 2016 ACS-5yr survey for predictive variables used in optimal EBLL rate predictive model
#For all states
data16 <- map_dfr(
  states,
  ~ get_acs(
    geography = "tract",
    variables = c(
      "B02001_005", "B02001_001", "B02001_003", "B11001_003",
      "B11001_001", "B11011_012", "B11011_002", "B15003_022", 
      "B15003_023", "B15003_024", "B15003_025", "B15003_001", 
      "B25002_003","B25002_001","B25034_010","B25034_011","B25034_001",
      "B25034_009","B25034_007",'B25034_008','B25034_011',"B25099_001",
      "B02001_002","B03003_003","B03003_001","B27010_017", "B27010_033", 
      "B27010_050", "B27010_066","B27010_001","B05009_002","B05009_001","B992707_001",
      "B992707_002","B05001_005","B05001_001", "B25003_001","B25003_003"
    ),
    year = 2016, state=.,
    survey = "acs5", geometry=FALSE
  )
)  

# Calculate the percentages for each category
data_16_pct <- data16 %>%
  pivot_wider(names_from = variable, values_from = estimate,
              id_cols = GEOID) %>%
  mutate(
    pct_asian = B02001_005 / B02001_001 * 100,
    pct_black = B02001_003 / B02001_001 * 100,
    pct_white = B02001_002 / B02001_001 * 100,
    pct_hispanic = B03003_003 / B03003_001 * 100,
    pct_married = B11001_003 / B11001_001 * 100,
    pct_female_hoh = B11011_012 / B11011_002 * 100,
    pct_COLL_higher = (B15003_022 + B15003_023+B15003_024+B15003_025) / B15003_001 * 100,
    pct_homes_vacant = B25002_003 / B25002_001 * 100,
    pct_home_pre1950 = (B25034_010 + B25034_011) / B25034_001 * 100,
    pct_home_pre1960 = (B25034_009+
      B25034_010 + B25034_011)/ B25034_001 * 100,
    pct_home_pre1970 = (B25034_008 + B25034_009+
                          B25034_010 + B25034_011)/ B25034_001 * 100,
    pct_home_pre1980 = (B25034_007 + B25034_008 + B25034_009+
      B25034_010 + B25034_011)/ B25034_001 * 100,
    pre1940 = B25034_011 / B25034_001 * 100,
    Median_HH_income = B25099_001,
    pct_no_health_insur = (B27010_017 + B27010_033+ B27010_050+B27010_066)/
      B27010_001 *100,
    pct_under_6 = B05009_002/ B05009_001 *100,
    Medicaid_coverage = B992707_002/B992707_001*100, #notated as percent in Table S1
    nat_US_citizen = B05001_005/B05001_001*100,      #notated as percent in Table S1
    pct_renters = B25003_003/B25003_001*100, 
    
  )

EBLL_model_tract_data_2016_ACS <- data_16_pct

#Save as an rds object
saveRDS(EBLL_model_tract_data_2016_ACS[,-c(2:38)], "EBLL_model_tract_data_2016_ACS_2.rds")

#Save as a csv file
write.csv(EBLL_model_tract_data_2016_ACS[,-c(2:38)], "EBLL_model_tract_data_2016_ACS_2.csv")


#2021 ACS-5YR
#For all states
data21 <- map_dfr(
  states,
  ~ get_acs(
    geography = "tract",
    variables = c(
      "B02001_005", "B02001_001", "B02001_003", "B11001_003",
      "B11001_001", "B11011_012", "B11011_002", "B15003_022", 
      "B15003_023", "B15003_024", "B15003_025", "B15003_001", 
      "B25002_003","B25002_001","B25034_010","B25034_011","B25034_001",
      "B25034_009","B25034_007",'B25034_008','B25034_011',"B25099_001",
      "B02001_002","B03003_003","B03003_001","B27010_017", "B27010_033", 
      "B27010_050", "B27010_066","B27010_001","B05009_002","B05009_001","B992707_001",
      "B992707_002","B05001_005","B05001_001","B25003_001","B25003_003"
    ),
    year = 2021, state=.,
    survey = "acs5", geometry=FALSE
  )
)  

# Calculate the percentages for each category
data_21_pct <- data21 %>%
  pivot_wider(names_from = variable, values_from = estimate,
              id_cols = GEOID) %>%
  mutate(
    pct_asian = B02001_005 / B02001_001 * 100,
    pct_black = B02001_003 / B02001_001 * 100,
    pct_white = B02001_002 / B02001_001 * 100,
    pct_hispanic = B03003_003 / B03003_001 * 100,
    pct_married = B11001_003 / B11001_001 * 100,
    pct_female_hoh = B11011_012 / B11011_002 * 100,
    pct_COLL_higher = (B15003_022 + B15003_023+B15003_024+B15003_025) / B15003_001 * 100,
    pct_homes_vacant = B25002_003 / B25002_001 * 100,
    pct_home_pre1950 = (B25034_010 + B25034_011) / B25034_001 * 100,
    pct_home_pre1960 = (B25034_009+
                          B25034_010 + B25034_011)/ B25034_001 * 100,
    pct_home_pre1970 = (B25034_008 + B25034_009+
                          B25034_010 + B25034_011)/ B25034_001 * 100,
    pct_home_pre1980 = (B25034_007 + B25034_008 + B25034_009+
                          B25034_010 + B25034_011)/ B25034_001 * 100,
    pre1940 = B25034_011 / B25034_001 * 100,
    Median_HH_income = B25099_001,
    pct_no_health_insur = (B27010_017 + B27010_033+ B27010_050+B27010_066)/
      B27010_001 *100,
    pct_under_6 = B05009_002/ B05009_001 *100,
    Medicaid_coverage = B992707_002/B992707_001*100,  #notated as percent in Table S1
    nat_US_citizen = B05001_005/B05001_001*100,       #notated as percent in Table S1
    pct_renters = B25003_003/B25003_001*100, 
    
  )

EBLL_model_tract_data_2021_ACS <- data_21_pct

#Save as an rds object
saveRDS(EBLL_model_tract_data_2021_ACS[,-c(2:38)], "EBLL_model_tract_data_2021_ACS_2.rds")

#Save as a csv file
write.csv(EBLL_model_tract_data_2021_ACS[,-c(2:38)], "EBLL_model_tract_data_2021_ACS_2.csv")


#2022 ACS-5YR
#For all states
data22 <- map_dfr(
  states,
  ~ get_acs(
    geography = "tract",
    variables = c(
      "B02001_005", "B02001_001", "B02001_003", "B11001_003",
      "B11001_001", "B11011_012", "B11011_002", "B15003_022", 
      "B15003_023", "B15003_024", "B15003_025", "B15003_001", 
      "B25002_003","B25002_001","B25034_010","B25034_011","B25034_001",
      "B25034_009","B25034_007",'B25034_008','B25034_011',"B25099_001",
      "B02001_002","B03003_003","B03003_001","B27010_017", "B27010_033", 
      "B27010_050", "B27010_066","B27010_001","B05009_002","B05009_001","B992707_001",
      "B992707_002","B05001_005","B05001_001","B25003_001","B25003_003"
    ),
    year = 2022, state=.,
    survey = "acs5", geometry=FALSE
  )
)  

# Calculate the percentages for each category
data_22_pct <- data22 %>%
  pivot_wider(names_from = variable, values_from = estimate,
              id_cols = GEOID) %>%
  mutate(
    pct_asian = B02001_005 / B02001_001 * 100,
    pct_black = B02001_003 / B02001_001 * 100,
    pct_white = B02001_002 / B02001_001 * 100,
    pct_hispanic = B03003_003 / B03003_001 * 100,
    pct_married = B11001_003 / B11001_001 * 100,
    pct_female_hoh = B11011_012 / B11011_002 * 100,
    pct_COLL_higher = (B15003_022 + B15003_023+B15003_024+B15003_025) / B15003_001 * 100,
    pct_homes_vacant = B25002_003 / B25002_001 * 100,
    pct_home_pre1950 = (B25034_010 + B25034_011) / B25034_001 * 100,
    pct_home_pre1960 = (B25034_009+
                          B25034_010 + B25034_011)/ B25034_001 * 100,
    pct_home_pre1970 = (B25034_008 + B25034_009 +
                          B25034_010 + B25034_011)/ B25034_001 * 100,
    pct_home_pre1980 = (B25034_007 + B25034_008 + B25034_009+
                          B25034_010 + B25034_011)/ B25034_001 * 100,
    pre1940 = B25034_011 / B25034_001 * 100,
    Median_HH_income = B25099_001,
    pct_no_health_insur = (B27010_017 + B27010_033+ B27010_050+B27010_066)/
      B27010_001 *100,
    pct_under_6 = B05009_002/ B05009_001 *100,
    Medicaid_coverage = B992707_002/B992707_001*100,  #notated as percent in Table S1
    nat_US_citizen = B05001_005/B05001_001*100,       #notated as percent in Table S1
    pct_renters = B25003_003/B25003_001*100,
    
  )

EBLL_model_tract_data_2022_ACS <- data_22_pct

#Save as an rds object
saveRDS(EBLL_model_tract_data_2022_ACS[,-c(2:38)], "EBLL_model_tract_data_2022_ACS_2.rds")

#Save as a csv file
write.csv(EBLL_model_tract_data_2022_ACS[,-c(2:38)], "EBLL_model_tract_data_2022_ACS_2.csv")
