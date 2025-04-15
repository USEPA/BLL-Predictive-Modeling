#Code for modeling EBLL rates, but filtering out census tracts with less than 50 EBLL tests

#Libraries required-----------
library(tidyverse)
library(spmodel)
library(ranger)
library(pROC)
library(parallel)
library(readxl)
library(caret)
library(readxl)
library(purrr)
library(MASS)
library(sf)

#Set the current working directly to properly load in files
setwd("~/Research/State_BLL_Data/EHP Paper BLL Modeling")

#Load in the data-----------
ACS2022 <- readRDS("~/Research/State_BLL_Data/EBLL_model_tract_data_2022_ACS_2.rds")
ACS2021 <- readRDS("~/Research/State_BLL_Data/EBLL_model_tract_data_2021_ACS_2.rds")
ACS2016 <- readRDS("~/Research/State_BLL_Data/EBLL_model_tract_data_2016_ACS_2.rds")

#Convert GEOIDs to numeric data
ACS2016$GEOID <- as.numeric(ACS2016$GEOID)
ACS2021$GEOID <- as.numeric(ACS2021$GEOID)
ACS2022$GEOID <- as.numeric(ACS2022$GEOID)

#Loading in imputed data, where tracts had a value between 1-4 imputed
States_EBLL_rates_ACS_data_combined <- read_excel("~/Research/State_BLL_Data/States_EBLL_rates_ACS_data_combined.xlsx", 
                                                  sheet = "States_Combined_EBLLs_tract_imp")

#Filter and clean the data----------
#Filter EBLL rate data by state
WI <- filter(States_EBLL_rates_ACS_data_combined, State=="WI")
MI <- filter(States_EBLL_rates_ACS_data_combined, State=="MI")
OH <- filter(States_EBLL_rates_ACS_data_combined, State=="OH")
MN <- filter(States_EBLL_rates_ACS_data_combined, State=="MN")
CA <- filter(States_EBLL_rates_ACS_data_combined, State=="CA")

#Merge/filter datasets
WI_EBLL <- merge(WI, ACS2021, by="GEOID")
MI_EBLL <- merge(MI, ACS2016, by="GEOID")
OH_EBLL <- merge(OH, ACS2016, by="GEOID")
MN_EBLL <- merge(MN, ACS2021, by="GEOID")
CA_EBLL <- merge(CA, ACS2022, by="GEOID")

#Individual state-level data (WI, MN, CA) filtered for census tracts with >= 50 kids tested
#Filter out census tracts with less than 50 kids tested for EBLLs
WI_EBLL <- filter(WI_EBLL, TESTED >=50)
MN_EBLL <- filter(MN_EBLL, TESTED >=50)
CA_EBLL <- filter(CA_EBLL, TESTED >=50)

#Stepwise nonspatial logistic regression to reduce the number of predictive variables----------

##CA---------
CA_EBLL_model_data <-
  CA_EBLL[,c(5,7:25)]

#Convert to numeric data
CA_EBLL_model_data <- map_df(CA_EBLL_model_data, as.numeric)

#Get percentiles of data
summary(CA_EBLL_model_data$EBLL_Rate)
#   Min. 1st Qu.  Median    Mean  3rd Qu.    Max. 
# 0.0000  0.8264  1.7605  2.3297  3.1579  28.6364 

#Add high/low EBLL rate column for logistic regression based on 3 Quartile value
#Value of 1 is above the 3rd Quartile, or 75th percentile
CA_EBLL_model_data$EBLL_75 <-
  if_else(CA_EBLL_model_data$EBLL_Rate >3.1579, 1, 0)

#Convert that EBLL_75 column to type factor
CA_EBLL_model_data$EBLL_75 <- 
  as.factor(CA_EBLL_model_data$EBLL_75)

#Remove EBLL rate continuous data
CA_EBLL_model_data <- CA_EBLL_model_data[,-c(1)]

#Remove missing data
CA_EBLL_model_data <- na.omit(CA_EBLL_model_data)

#Stepwise logistic regression
set.seed(123)
training.samples <-  CA_EBLL_model_data$EBLL_75 %>% 
  createDataPartition(p = 0.8, list = FALSE)
train.data  <- CA_EBLL_model_data[training.samples, ]
test.data <- CA_EBLL_model_data[-training.samples, ]

# Fit the model
model <- glm(EBLL_75 ~., data = train.data, family = binomial) %>%
  stepAIC(trace = FALSE)
# Summarize the final selected model
summary(model)
# Make predictions
probabilities <- model %>% predict(test.data, type = "response")
predicted.classes <- ifelse(probabilities > 0.5, 1, 0)
# Model accuracy
mean(predicted.classes==test.data$EBLL_75)

#odds ratio tables
#calculate odds ratio and 95% confidence interval for each predictor variable 
exp(cbind(Odds_Ratio = coef(model), confint(model)))

##MI-------
MI_EBLL_model_data <-
  MI_EBLL[,c(5,7:25)]

#Convert to numeric data
MI_EBLL_model_data <- map_df(MI_EBLL_model_data, as.numeric)

#Get percentiles of data
summary(MI_EBLL_model_data$EBLL_Rate)
# Min. 1st Qu.  Median    Mean  3rd Qu.    Max. 
#0.000   0.813   2.038   3.453   4.233  33.733 

#Add high/low EBLL rate column for logistic regression based on 3 Quartile value
#Value of 1 is above the 3rd Quartile, or 75th percentile
MI_EBLL_model_data$EBLL_75 <-
  if_else(MI_EBLL_model_data$EBLL_Rate >4.233, 1, 0)

#Convert that EBLL_75 column to type factor
MI_EBLL_model_data$EBLL_75 <- 
  as.factor(MI_EBLL_model_data$EBLL_75)

#Remove EBLL rate continuous data
MI_EBLL_model_data <- MI_EBLL_model_data[,-c(1)]

#Remove missing data
MI_EBLL_model_data <- na.omit(MI_EBLL_model_data)

#Stepwise logistic regression
set.seed(123)
training.samples <-  MI_EBLL_model_data$EBLL_75 %>% 
  createDataPartition(p = 0.8, list = FALSE)
train.data  <- MI_EBLL_model_data[training.samples, ]
test.data <- MI_EBLL_model_data[-training.samples, ]

# Fit the model
model <- glm(EBLL_75 ~., data = train.data, family = binomial) %>%
  stepAIC(trace = FALSE)
# Summarize the final selected model
summary(model)
# Make predictions
probabilities <- model %>% predict(test.data, type = "response")
predicted.classes <- ifelse(probabilities > 0.5, 1, 0)
# Model accuracy
mean(predicted.classes==test.data$EBLL_75)

#odds ratio tables
#calculate odds ratio and 95% confidence interval for each predictor variable 
exp(cbind(Odds_Ratio = coef(model), confint(model)))

##OH----------------
OH_EBLL_model_data <-
  OH_EBLL[,c(5,7:25)]

#Convert to numeric data
OH_EBLL_model_data <- map_df(OH_EBLL_model_data, as.numeric)

#Get percentiles of data
summary(OH_EBLL_model_data$EBLL_Rate)
#   Min. 1st Qu.  Median  Mean  3rd Qu.    Max. 
#0.0000  0.8772  2.2190  4.1318  5.1874 36.1284 

#Add high/low EBLL rate column for logistic regression based on 3 Quartile value
#Value of 1 is above the 3rd Quartile, or 75th percentile
OH_EBLL_model_data$EBLL_75 <-
  if_else(OH_EBLL_model_data$EBLL_Rate >5.1874, 1, 0)

#Convert that EBLL_75 column to type factor
OH_EBLL_model_data$EBLL_75 <- 
  as.factor(OH_EBLL_model_data$EBLL_75)

#Remove EBLL rate continuous data
OH_EBLL_model_data <- OH_EBLL_model_data[,-c(1)]

#Remove missing data
OH_EBLL_model_data <- na.omit(OH_EBLL_model_data)

#Stepwise logistic regression
set.seed(123)
training.samples <-  OH_EBLL_model_data$EBLL_75 %>% 
  createDataPartition(p = 0.8, list = FALSE)
train.data  <- OH_EBLL_model_data[training.samples, ]
test.data <- OH_EBLL_model_data[-training.samples, ]

# Fit the model
model <- glm(EBLL_75 ~., data = train.data, family = binomial) %>%
  stepAIC(trace = FALSE)
# Summarize the final selected model
summary(model)
# Make predictions
probabilities <- model %>% predict(test.data, type = "response")
predicted.classes <- ifelse(probabilities > 0.5, 1, 0)
# Model accuracy
mean(predicted.classes==test.data$EBLL_75)

#odds ratio tables
#calculate odds ratio and 95% confidence interval for each predictor variable 
exp(cbind(Odds_Ratio = coef(model), confint(model)))

##WI--------
WI_EBLL_model_data <-
  WI_EBLL[,c(5,7:25)]

#Convert to numeric data
WI_EBLL_model_data <- map_df(WI_EBLL_model_data, as.numeric)

#Get percentiles of data
summary(WI_EBLL_model_data$EBLL_Rate)
# Min. 1st Qu.  Median    Mean  3rd Qu.    Max. 
#0.000   0.578   1.695   2.838   3.750  24.684

#Add high/low EBLL rate column for logistic regression based on 3 Quartile value
#Value of 1 is above the 3rd Quartile, or 75th percentile
WI_EBLL_model_data$EBLL_75 <-
  if_else(WI_EBLL_model_data$EBLL_Rate >3.7742, 1, 0)

#Convert that EBLL_75 column to type factor
WI_EBLL_model_data$EBLL_75 <- 
  as.factor(WI_EBLL_model_data$EBLL_75)

#Remove EBLL rate continuous data
WI_EBLL_model_data <- WI_EBLL_model_data[,-c(1)]

#Remove missing data
WI_EBLL_model_data <- na.omit(WI_EBLL_model_data)

#Stepwise logistic regression
set.seed(123)
training.samples <-  WI_EBLL_model_data$EBLL_75 %>% 
  createDataPartition(p = 0.8, list = FALSE)
train.data  <- WI_EBLL_model_data[training.samples, ]
test.data <- WI_EBLL_model_data[-training.samples, ]

# Fit the model
model <- glm(EBLL_75 ~., data = train.data, family = binomial) %>%
  stepAIC(trace = FALSE)
# Summarize the final selected model
summary(model)
# Make predictions
probabilities <- model %>% predict(test.data, type = "response")
predicted.classes <- ifelse(probabilities > 0.5, 1, 0)
# Model accuracy
mean(predicted.classes==test.data$EBLL_75)

#odds ratio tables
#calculate odds ratio and 95% confidence interval for each predictor variable 
exp(cbind(Odds_Ratio = coef(model), confint(model)))

##MN------
MN_EBLL_model_data <-
  MN_EBLL[,c(5,7:25)]

#Convert to numeric data
MN_EBLL_model_data <- map_df(MN_EBLL_model_data, as.numeric)

#Get percentiles of data
summary(MN_EBLL_model_data$EBLL_Rate)
#   Min. 1st Qu.  Median    Mean  3rd Qu.    Max. 
# 0.0000  0.0000  0.6329  1.1299  1.7094  9.6296 

#Add high/low EBLL rate column for logistic regression based on 3 Quartile value
#Value of 1 is above the 3rd Quartile, or 75th percentile
MN_EBLL_model_data$EBLL_75 <-
  if_else(MN_EBLL_model_data$EBLL_Rate >1.7094, 1, 0)

#Convert that EBLL_75 column to type factor
MN_EBLL_model_data$EBLL_75 <- 
  as.factor(MN_EBLL_model_data$EBLL_75)

#Remove EBLL rate continuous data
MN_EBLL_model_data <- MN_EBLL_model_data[,-c(1)]

#Remove missing data
MN_EBLL_model_data <- na.omit(MN_EBLL_model_data)

#Stepwise logistic regression
set.seed(123)
training.samples <-  MN_EBLL_model_data$EBLL_75 %>% 
  createDataPartition(p = 0.8, list = FALSE)
train.data  <- MN_EBLL_model_data[training.samples, ]
test.data <- MN_EBLL_model_data[-training.samples, ]

# Fit the model
model <- glm(EBLL_75 ~., data = train.data, family = binomial) %>%
  stepAIC(trace = FALSE)
# Summarize the final selected model
summary(model)
# Make predictions
probabilities <- model %>% predict(test.data, type = "response")
predicted.classes <- ifelse(probabilities > 0.5, 1, 0)
# Model accuracy
mean(predicted.classes==test.data$EBLL_75)

#odds ratio tables
#calculate odds ratio and 95% confidence interval for each predictor variable 
exp(cbind(Odds_Ratio = coef(model), confint(model)))

#Spatial model comparisons-------

##Data cleaning/merging---------

#Make data frames spatial (sf) objects
#Load in spatial census tract data
library(tigris)
# Download 2010 or 2020 census tract boundaries for each state
OH_tracts <- tracts("OH", year=2010) 
MI_tracts <- tracts("MI", year=2010)
WI_tracts <- tracts("WI", year=2020)
MN_tracts <- tracts("MN", year=2020)
CA_tracts <- tracts("CA", year=2020)

#Rename GEOID columns
names(OH_tracts)[names(OH_tracts) == "GEOID10"] <- "GEOID"
#Convert GEOID column to type numeric
OH_tracts$GEOID <-
  as.numeric(OH_tracts$GEOID)

#Rename GEOID columns
names(MI_tracts)[names(MI_tracts) == "GEOID10"] <- "GEOID"
#Convert GEOID column to type numeric
MI_tracts$GEOID <-
  as.numeric(MI_tracts$GEOID)

#Rename GEOID columns
names(WI_tracts)[names(WI_tracts) == "GEOID10"] <- "GEOID"
#Convert GEOID column to type numeric
WI_tracts$GEOID <-
  as.numeric(WI_tracts$GEOID)

#Rename GEOID columns
names(MN_tracts)[names(MN_tracts) == "GEOID10"] <- "GEOID"
#Convert GEOID column to type numeric
MN_tracts$GEOID <-
  as.numeric(MN_tracts$GEOID)

#Rename GEOID columns
names(CA_tracts)[names(CA_tracts) == "GEOID10"] <- "GEOID"
#Convert GEOID column to type numeric
CA_tracts$GEOID <-
  as.numeric(CA_tracts$GEOID)

#Merge with state non-spatial data
OH_spatial_EBLL <- merge(OH_EBLL[,c(1,5,7:25)], OH_tracts, by="GEOID")

MI_spatial_EBLL <- merge(MI_EBLL[,c(1,5,7:25)], MI_tracts, by="GEOID")

WI_spatial_EBLL <- merge(WI_EBLL[,c(1,5,7:25)], WI_tracts, by="GEOID")

MN_spatial_EBLL <- merge(MN_EBLL[,c(1,5,7:25)], MN_tracts, by="GEOID")

CA_spatial_EBLL <- merge(CA_EBLL[,c(1,5,7:25)], CA_tracts, by="GEOID")

#All five states together
#Merge with state non-spatial data
OH_spatial_EBLL2 <- merge(OH_EBLL[,c(1,5,7:25)],OH_tracts[,c(4,13)], by="GEOID")

MI_spatial_EBLL2 <- merge(MI_EBLL[,c(1,5,7:25)],MI_tracts[,c(4,13)], by="GEOID")

WI_spatial_EBLL2 <- merge(WI_EBLL[,c(1,5,7:25)],WI_tracts[,c(4,13)], by="GEOID")

MN_spatial_EBLL2 <- merge(MN_EBLL[,c(1,5,7:25)],MN_tracts[,c(4,13)], by="GEOID")

CA_spatial_EBLL2 <- merge(CA_EBLL[,c(1,5,7:25)],CA_tracts[,c(4,13)], by="GEOID")

States_spatial_EBLL <- rbind(OH_spatial_EBLL2,MI_spatial_EBLL2, WI_spatial_EBLL2,
                             MN_spatial_EBLL2, CA_spatial_EBLL2)

###CA---------
#Add high/low EBLL rate column for logistic regression based on 3rd Quartile value
#Value of 1 is above the 3rd Quartile, or 75th percentile
CA_spatial_EBLL$EBLL_75 <-
  if_else(CA_spatial_EBLL$EBLL_Rate >3.1579, 1, 0)

#Convert that EBLL_75 column to type factor
CA_spatial_EBLL$EBLL_75 <- 
  as.factor(CA_spatial_EBLL$EBLL_75)

#Remove data columns not needed for modeling
CA_spatial_EBLL <- CA_spatial_EBLL[,-c(1:2,22:32)]

#Convert to numeric data
CA_spatial_EBLL_1 <- map_df(CA_spatial_EBLL[,c(1:19)], as.numeric)

#Bind back to spatial data
CA_spatial_EBLL <- cbind(CA_spatial_EBLL[,c(20:21)], CA_spatial_EBLL_1)

#Remove missing data from relevant predictive variables so can run in ranger models for random forest
#(best variables with p <0.05 from non-spatial stepwise logistic regression)
CA_spatial_EBLL <- na.omit(CA_spatial_EBLL[,c("pct_asian","pct_black", 
                                              "pct_hispanic",
                                              "pct_homes_vacant","pct_COLL_higher",
                                              "pct_home_pre1980","pre1940",
                                              "pct_renters","nat_US_citizen",
                                              "EBLL_75","geometry")])

#Convert the data frames to sf objects
library(sf)
CA_spatial_EBLL <-
  st_as_sf(CA_spatial_EBLL)

#Save as an RDS file
saveRDS(CA_spatial_EBLL, 
        file = "CA_spatial_EBLL_50.rds")

###WI---------
#Add high/low EBLL rate column for logistic regression based on 3rd Quartile value
#Value of 1 is above the 3rd Quartile, or 75th percentile
WI_spatial_EBLL$EBLL_75 <-
  if_else(WI_spatial_EBLL$EBLL_Rate > 3.750, 1, 0)

#Convert that EBLL_75 column to type factor
WI_spatial_EBLL$EBLL_75 <- 
  as.factor(WI_spatial_EBLL$EBLL_75)

#Remove data columns not needed for modeling
WI_spatial_EBLL <- WI_spatial_EBLL[,-c(1:2,22:32)]

#Convert to numeric data
WI_spatial_EBLL_1 <- map_df(WI_spatial_EBLL[,c(1:19)], as.numeric)

#Bind back to spatial data
WI_spatial_EBLL <- cbind(WI_spatial_EBLL[,c(20:21)], WI_spatial_EBLL_1)

#Remove missing data from relevant predictive variables so can run in ranger models for random forest
#(best variables with p <0.05 from non-spatial stepwise logistic regression)
WI_spatial_EBLL <- na.omit(WI_spatial_EBLL[,c("pct_black", "pct_female_hoh",
                                              "pct_homes_vacant","pct_home_pre1980",
                                              "pre1940",
                                              "Median_HH_income", "pct_no_health_insur",
                                              "pct_renters",
                                              "EBLL_75","geometry")])

#Convert the data frames to sf objects
library(sf)
WI_spatial_EBLL <-
  st_as_sf(WI_spatial_EBLL)

#Save as an RDS file
saveRDS(WI_spatial_EBLL, 
        file = "WI_spatial_EBLL_50.rds")

###MI---------
#Add high/low EBLL rate column for logistic regression based on 3rd Quartile value
#Value of 1 is above the 3rd Quartile, or 75th percentile
MI_spatial_EBLL$EBLL_75 <-
  if_else(MI_spatial_EBLL$EBLL_Rate > 4.233, 1, 0)

#Convert that EBLL_75 column to type factor
MI_spatial_EBLL$EBLL_75 <- 
  as.factor(MI_spatial_EBLL$EBLL_75)

#Remove data columns not needed for modeling
MI_spatial_EBLL <- MI_spatial_EBLL[,-c(1:2,22:32,34:35)]

#Convert to numeric data
MI_spatial_EBLL_1 <- map_df(MI_spatial_EBLL[,c(1:19)], as.numeric)

#Bind back to spatial data
MI_spatial_EBLL <- cbind(MI_spatial_EBLL[,c(20:21)], MI_spatial_EBLL_1)

#Remove missing data from relevant predictive variables so can run in ranger models for random forest
#(best variables with p <0.05 from non-spatial stepwise logistic regression)
MI_spatial_EBLL <- na.omit(MI_spatial_EBLL[,c("pct_asian",
                                              "pct_black", "pct_hispanic",
                                              "pct_home_pre1950",
                                              "pct_home_pre1970",
                                              "pre1940", "Median_HH_income",
                                              "nat_US_citizen",
                                              "EBLL_75", "geometry")])

#Convert the data frames to sf objects
library(sf)
MI_spatial_EBLL <-
  st_as_sf(MI_spatial_EBLL)

#Save as an RDS file
saveRDS(MI_spatial_EBLL, 
        file = "MI_spatial_EBLL.rds")

###MN---------
#Add high/low EBLL rate column for logistic regression based on 3rd Quartile value
#Value of 1 is above the 3rd Quartile, or 75th percentile
MN_spatial_EBLL$EBLL_75 <-
  if_else(MN_spatial_EBLL$EBLL_Rate > 1.7094, 1, 0)

#Convert that EBLL_75 column to type factor
MN_spatial_EBLL$EBLL_75 <- 
  as.factor(MN_spatial_EBLL$EBLL_75)

#Remove data columns not needed for modeling
MN_spatial_EBLL <- MN_spatial_EBLL[,-c(1:2,22:32)]

#Convert to numeric data
MN_spatial_EBLL_1 <- map_df(MN_spatial_EBLL[,c(1:19)], as.numeric)

#Bind back to spatial data
MN_spatial_EBLL <- cbind(MN_spatial_EBLL[,c(20:21)], MN_spatial_EBLL_1)

#Remove missing data from relevant predictive variables so can run in ranger models for random forest
#(best variables with p <0.05 from non-spatial stepwise logistic regression)
MN_spatial_EBLL <- na.omit(MN_spatial_EBLL[,c("pct_asian","pct_hispanic",
                                              "pre1940", "Median_HH_income",
                                              "pct_renters",
                                              "EBLL_75","geometry")])

#Convert the data frames to sf objects
library(sf)
MN_spatial_EBLL <-
  st_as_sf(MN_spatial_EBLL)

#Save as an RDS file
saveRDS(MN_spatial_EBLL, 
        file = "MN_spatial_EBLL_50.rds")

###OH---------
#Add high/low EBLL rate column for logistic regression based on 3rd Quartile value
#Value of 1 is above the 3rd Quartile, or 75th percentile
OH_spatial_EBLL$EBLL_75 <-
  if_else(OH_spatial_EBLL$EBLL_Rate > 5.1874, 1, 0)

#Convert that EBLL_75 column to type factor
OH_spatial_EBLL$EBLL_75 <- 
  as.factor(OH_spatial_EBLL$EBLL_75)

#Remove data columns not needed for modeling
OH_spatial_EBLL <- OH_spatial_EBLL[,-c(1:2,22:32,34:35)]

#Convert to numeric data
OH_spatial_EBLL_1 <- map_df(OH_spatial_EBLL[,c(1:19)], as.numeric)

#Bind back to spatial data
OH_spatial_EBLL <- cbind(OH_spatial_EBLL[,c(20:21)], OH_spatial_EBLL_1)

#Remove missing data from relevant predictive variables so can run in ranger models for random forest
#(best variables with p <0.05 from non-spatial stepwise logistic regression)
OH_spatial_EBLL <- na.omit(OH_spatial_EBLL[,c("pct_female_hoh",
                                              "pct_white","pct_COLL_higher",
                                              "pct_homes_vacant","pct_home_pre1960",
                                              "Median_HH_income", "pct_renters",
                                              "pre1940","Medicaid_coverage",
                                              "EBLL_75","geometry")])

#Convert the data frames to sf objects
library(sf)
OH_spatial_EBLL <-
  st_as_sf(OH_spatial_EBLL)

#Save as an RDS file
saveRDS(OH_spatial_EBLL, 
        file = "OH_spatial_EBLL.rds")

##Actual model comparison----------
#EBLL rate thresholds based on 75th percentile
#Run locally (Local=TRUE) for computational efficiency

###CA-----------
# set seed (some randomness in ranger/big data spmodel)
set.seed(0)

# store functions
cv <- function(unique_index, data, local) {
  
  print(unique_index)
  
  # find index
  which_index <- which(data$index == unique_index)
  # # training/test data
  data_train <- data[-which_index, ]
  data_test <- data[which_index, ]
  
  # fit random forest models
  # "regular" random forest ranger model
  rf <- ranger(EBLL_75 ~  pct_homes_vacant  + 
                 pct_home_pre1980 + pre1940  + nat_US_citizen + 
                 pct_renters,
               data = data.frame(data_train), probability = TRUE)
  
  
  rf_preds <- rf$predictions
  success_column <- which(colnames(rf_preds) == "1")  
  rf_preds_success <- rf_preds[, success_column]
  data_train$ranger_resid <- as.numeric(as.character(data_train$EBLL_75)) - rf_preds_success
  data_train$ranger_resid_scaled <- data_train$ranger_resid / sqrt(rf_preds_success * (1 - rf_preds_success))
  
  # model spatial residuals
  # spatial random forest model
  spmod <- splm(ranger_resid_scaled ~ 1, data = data_train, spcov_type = "exponential",
                local = local)
  
  # predict for ranger models
  preds_ranger <- predict(rf, data = data.frame(data_test))$predictions[, success_column]
  preds_spatial_resid_scaled <- predict(spmod, newdata = data_test, local = local)
  preds_spatial_resid <- preds_spatial_resid_scaled * sqrt(preds_ranger * (1 - preds_ranger))
  preds_ranger_spatial <- preds_ranger + preds_spatial_resid
  preds_ranger_spatial <- pmin(1, preds_ranger_spatial)
  preds_ranger_spatial <- pmax(0, preds_ranger_spatial)
  
  # fit glm model
  # binomial family, so essentially logistic regression
  gmod <- glm(
    formula = EBLL_75 ~  pct_homes_vacant  + 
      pct_home_pre1980 + pre1940  + nat_US_citizen + 
      pct_renters,
    family = "binomial",
    data = data.frame(data_train)
  ) 
  
  # fir spatial glm model
  spgmod <- spglm(
    formula = EBLL_75 ~  pct_homes_vacant  + 
      pct_home_pre1980 + pre1940  + nat_US_citizen + 
      pct_renters, 
    family = "binomial",
    data = data_train,
    spcov_type = "exponential",
    local = local
  )
  
  # predictions for glm models
  preds_gmod <- predict(gmod, newdata = data_test, type = "response")
  preds_spgmod <- predict(spgmod, newdata = data_test, type = "response", local = local)
  
  # return output
  list(
    obs = as.numeric(as.character(data_test$EBLL_75)),
    pred_ranger = preds_ranger,
    pred = preds_ranger_spatial,
    pred_gmod = preds_gmod,
    pred_spgmod = preds_spgmod
  )
}

#Function for generating model performance statistics
get_statistics <- function(out) {
  
  #observed values from models and predicted values from models
  obs <- as.numeric(as.character(unlist(lapply(out, function(x) x$obs))))
  pred_ranger <- unlist(lapply(out, function(x) x$pred_ranger))
  pred_ranger_spatial <- unlist(lapply(out, function(x) x$pred))
  pred_gmod <- unlist(lapply(out, function(x) x$pred_gmod))
  pred_spgmod <- unlist(lapply(out, function(x) x$pred_spgmod))
  
  #prediction error for each model
  ranger_error <- obs - pred_ranger
  spatial_error <- obs - pred_ranger_spatial
  gmod_error <- obs - pred_gmod
  spgmod_error <- obs - pred_spgmod
  
  # bias
  bias <- c(
    mean(ranger_error),
    mean(spatial_error),
    mean(gmod_error),
    mean(spgmod_error)
  )
  
  # mse
  mse <- c(
    # mse
    mean(ranger_error^2),
    mean(spatial_error^2),
    mean(gmod_error^2),
    mean(spgmod_error^2)
  )
  
  # rmse
  rmse <- sqrt(mse)
  
  # mae
  mae <- c(
    mean(abs(ranger_error)),
    mean(abs(spatial_error)),
    mean(abs(gmod_error)),
    mean(abs(spgmod_error))
  )
  
  # medae
  medae <- c(
    median(abs(ranger_error)),
    median(abs(spatial_error)),
    median(abs(gmod_error)),
    median(abs(spgmod_error))
  )
  
  #auc
  auc <- c(
    unlist(auc(roc(response = obs, predictor = pred_ranger, direction = "<", quiet = TRUE))),
    as.vector(auc(roc(response = obs, predictor = pred_ranger_spatial, direction = "<", quiet = TRUE))),
    as.vector(auc(roc(response = obs, predictor = pred_gmod, direction = "<", quiet = TRUE))),
    as.vector(auc(roc(response = obs, predictor = pred_spgmod, direction = "<", quiet = TRUE)))
  )
  
  #balanced accuracy based on: (Sensitivity + Specificity) / 2
  calculate_balanced_accuracy <- function(obs, pred) {
    # Create a confusion matrix
    cm <- table(obs, pred)
    
    # Calculate recall for each class
    recall_class_0 <- cm[1, 1] / sum(cm[1, ])  # True positive rate for class 0
    recall_class_1 <- cm[2, 2] / sum(cm[2, ])  # True positive rate for class 1
    
    # Calculate balanced accuracy
    balanced_accuracy <- (recall_class_0 + recall_class_1) / 2
    return(balanced_accuracy)
  }
  
  balanced_accuracy <- c(
    calculate_balanced_accuracy(obs, ifelse(pred_ranger >= 0.5, 1, 0)),
    calculate_balanced_accuracy(obs, ifelse(pred_ranger_spatial >= 0.5, 1, 0)),
    calculate_balanced_accuracy(obs, ifelse(pred_gmod >= 0.5, 1, 0)),
    calculate_balanced_accuracy(obs, ifelse(pred_spgmod >= 0.5, 1, 0))
  )
  
  #classification accuracy based on 0.5 probability threshold
  accuracy <- c(
    as.vector(sum(diag(table(obs, 
                             ifelse(pred_ranger >= 0.5, 1, 0)))) / sum(table(obs, ifelse(pred_ranger >= 0.5, 1, 0)))),
    as.vector(sum(diag(table(obs, 
                             ifelse(pred_ranger_spatial >= 0.5, 1, 0)))) / sum(table(obs, ifelse(pred_ranger_spatial >= 0.5, 1, 0)))),
    as.vector(sum(diag(table(obs, 
                             ifelse(pred_gmod >= 0.5, 1, 0)))) / sum(table(obs, ifelse(pred_gmod >= 0.5, 1, 0)))),
    as.vector(sum(diag(table(obs, 
                             ifelse(pred_spgmod >= 0.5, 1, 0)))) / sum(table(obs, ifelse(pred_spgmod >= 0.5, 1, 0))))
  )
  
  type <- c("rf", "rf", "glm", "glm")
  spatial <- c("nonspatial", "spatial", "nonspatial", "spatial")
  
  data.frame(
    type, spatial, bias, mse, rmse, mae, medae, auc, balanced_accuracy, accuracy
  )
  
}

# 10-fold cross validation
# k=10 here
unique_index <- 1:10
CA_spatial_EBLL_50$index <- sample(rep(unique_index, length.out = NROW(CA_spatial_EBLL_50)))

# if parallel
nc <- 5
cl <- makeCluster(nc)
clusterEvalQ(cl, {
  library(ranger)
  library(spmodel)
})
out_safely <- parLapply(cl, unique_index, safely(cv), data = CA_spatial_EBLL_50, 
                        local = TRUE)
stopCluster(cl)

# any errors?
sum(sapply(out_safely, function(x) is.null(x$result)))

# find statistics
out <- lapply(out_safely, function(x) x$result)
get_statistics(out)

###WI-----------
# set seed (some randomness in ranger/big data spmodel)
set.seed(0)

# store functions
cv <- function(unique_index, data, local) {
  
  print(unique_index)
  
  # find index
  which_index <- which(data$index == unique_index)
  # # training/test data
  data_train <- data[-which_index, ]
  data_test <- data[which_index, ]
  
  # fit random forest models
  # "regular" random forest ranger model
  rf <- ranger(EBLL_75 ~  pct_home_pre1980 +
                 pct_homes_vacant  + pre1940 + Median_HH_income + 
                  pct_renters,
               data = data.frame(data_train), probability = TRUE)
  
  
  rf_preds <- rf$predictions
  success_column <- which(colnames(rf_preds) == "1")  
  rf_preds_success <- rf_preds[, success_column]
  data_train$ranger_resid <- as.numeric(as.character(data_train$EBLL_75)) - rf_preds_success
  data_train$ranger_resid_scaled <- data_train$ranger_resid / sqrt(rf_preds_success * (1 - rf_preds_success))
  
  # model spatial residuals
  # spatial random forest model
  spmod <- splm(ranger_resid_scaled ~ 1, data = data_train, spcov_type = "exponential",
                local = local)
  
  # predict for ranger models
  preds_ranger <- predict(rf, data = data.frame(data_test))$predictions[, success_column]
  preds_spatial_resid_scaled <- predict(spmod, newdata = data_test, local = local)
  preds_spatial_resid <- preds_spatial_resid_scaled * sqrt(preds_ranger * (1 - preds_ranger))
  preds_ranger_spatial <- preds_ranger + preds_spatial_resid
  preds_ranger_spatial <- pmin(1, preds_ranger_spatial)
  preds_ranger_spatial <- pmax(0, preds_ranger_spatial)
  
  # fit glm model
  # binomial family, so essentially logistic regression
  gmod <- glm(
    formula = EBLL_75 ~ pct_home_pre1980 +
      pct_homes_vacant  + pre1940 + Median_HH_income + 
     pct_renters,
    family = "binomial",
    data = data.frame(data_train)
  ) 
  
  # fir spatial glm model
  spgmod <- spglm(
    formula = EBLL_75 ~ pct_home_pre1980 +
      pct_homes_vacant + pre1940 + Median_HH_income + 
      pct_renters, 
    family = "binomial",
    data = data_train,
    spcov_type = "exponential",
    local = local
  )
  
  # predictions for glm models
  preds_gmod <- predict(gmod, newdata = data_test, type = "response")
  preds_spgmod <- predict(spgmod, newdata = data_test, type = "response", local = local)
  
  # return output
  list(
    obs = as.numeric(as.character(data_test$EBLL_75)),
    pred_ranger = preds_ranger,
    pred = preds_ranger_spatial,
    pred_gmod = preds_gmod,
    pred_spgmod = preds_spgmod
  )
}

#Function for generating model performance statistics
get_statistics <- function(out) {
  
  #observed values from models and predicted values from models
  obs <- as.numeric(as.character(unlist(lapply(out, function(x) x$obs))))
  pred_ranger <- unlist(lapply(out, function(x) x$pred_ranger))
  pred_ranger_spatial <- unlist(lapply(out, function(x) x$pred))
  pred_gmod <- unlist(lapply(out, function(x) x$pred_gmod))
  pred_spgmod <- unlist(lapply(out, function(x) x$pred_spgmod))
  
  #prediction error for each model
  ranger_error <- obs - pred_ranger
  spatial_error <- obs - pred_ranger_spatial
  gmod_error <- obs - pred_gmod
  spgmod_error <- obs - pred_spgmod
  
  # bias
  bias <- c(
    mean(ranger_error),
    mean(spatial_error),
    mean(gmod_error),
    mean(spgmod_error)
  )
  
  # mse
  mse <- c(
    # mse
    mean(ranger_error^2),
    mean(spatial_error^2),
    mean(gmod_error^2),
    mean(spgmod_error^2)
  )
  
  # rmse
  rmse <- sqrt(mse)
  
  # mae
  mae <- c(
    mean(abs(ranger_error)),
    mean(abs(spatial_error)),
    mean(abs(gmod_error)),
    mean(abs(spgmod_error))
  )
  
  # medae
  medae <- c(
    median(abs(ranger_error)),
    median(abs(spatial_error)),
    median(abs(gmod_error)),
    median(abs(spgmod_error))
  )
  
  #auc
  auc <- c(
    unlist(auc(roc(response = obs, predictor = pred_ranger, direction = "<", quiet = TRUE))),
    as.vector(auc(roc(response = obs, predictor = pred_ranger_spatial, direction = "<", quiet = TRUE))),
    as.vector(auc(roc(response = obs, predictor = pred_gmod, direction = "<", quiet = TRUE))),
    as.vector(auc(roc(response = obs, predictor = pred_spgmod, direction = "<", quiet = TRUE)))
  )
  
  #balanced accuracy based on: (Sensitivity + Specificity) / 2
  calculate_balanced_accuracy <- function(obs, pred) {
    # Create a confusion matrix
    cm <- table(obs, pred)
    
    # Calculate recall for each class
    recall_class_0 <- cm[1, 1] / sum(cm[1, ])  # True positive rate for class 0
    recall_class_1 <- cm[2, 2] / sum(cm[2, ])  # True positive rate for class 1
    
    # Calculate balanced accuracy
    balanced_accuracy <- (recall_class_0 + recall_class_1) / 2
    return(balanced_accuracy)
  }
  
  balanced_accuracy <- c(
    calculate_balanced_accuracy(obs, ifelse(pred_ranger >= 0.5, 1, 0)),
    calculate_balanced_accuracy(obs, ifelse(pred_ranger_spatial >= 0.5, 1, 0)),
    calculate_balanced_accuracy(obs, ifelse(pred_gmod >= 0.5, 1, 0)),
    calculate_balanced_accuracy(obs, ifelse(pred_spgmod >= 0.5, 1, 0))
  )
  
  #classification accuracy based on 0.5 probability threshold
  accuracy <- c(
    as.vector(sum(diag(table(obs, 
                             ifelse(pred_ranger >= 0.5, 1, 0)))) / sum(table(obs, ifelse(pred_ranger >= 0.5, 1, 0)))),
    as.vector(sum(diag(table(obs, 
                             ifelse(pred_ranger_spatial >= 0.5, 1, 0)))) / sum(table(obs, ifelse(pred_ranger_spatial >= 0.5, 1, 0)))),
    as.vector(sum(diag(table(obs, 
                             ifelse(pred_gmod >= 0.5, 1, 0)))) / sum(table(obs, ifelse(pred_gmod >= 0.5, 1, 0)))),
    as.vector(sum(diag(table(obs, 
                             ifelse(pred_spgmod >= 0.5, 1, 0)))) / sum(table(obs, ifelse(pred_spgmod >= 0.5, 1, 0))))
  )
  
  type <- c("rf", "rf", "glm", "glm")
  spatial <- c("nonspatial", "spatial", "nonspatial", "spatial")
  
  data.frame(
    type, spatial, bias, mse, rmse, mae, medae, auc, balanced_accuracy, accuracy
  )
  
}

# 10-fold cross validation
# k=10 here
unique_index <- 1:10
WI_spatial_EBLL_50$index <- sample(rep(unique_index, length.out = NROW(WI_spatial_EBLL_50)))

# if parallel
nc <- 5
cl <- makeCluster(nc)
clusterEvalQ(cl, {
  library(ranger)
  library(spmodel)
})
out_safely <- parLapply(cl, unique_index, safely(cv), data = WI_spatial_EBLL_50, 
                        local = TRUE)
stopCluster(cl)

# any errors?
sum(sapply(out_safely, function(x) is.null(x$result)))

# find statistics
out <- lapply(out_safely, function(x) x$result)
get_statistics(out)

###MI-----------
# set seed (some randomness in ranger/big data spmodel)
set.seed(0)

# store functions
cv <- function(unique_index, data, local) {
  
  print(unique_index)
  
  # find index
  which_index <- which(data$index == unique_index)
  # # training/test data
  data_train <- data[-which_index, ]
  data_test <- data[which_index, ]
  
  # fit random forest models
  # "regular" random forest ranger model
  rf <- ranger(EBLL_75 ~ pre1940 + Median_HH_income,
               data = data.frame(data_train), probability = TRUE)
  
  rf_preds <- rf$predictions
  success_column <- which(colnames(rf_preds) == "1")  
  rf_preds_success <- rf_preds[, success_column]
  data_train$ranger_resid <- as.numeric(as.character(data_train$EBLL_75)) - rf_preds_success
  data_train$ranger_resid_scaled <- data_train$ranger_resid / (sqrt(rf_preds_success * (1 - rf_preds_success)) + 0.1) #0.1 scaling factor added to deal with NA/inf values
  
  # model spatial residuals
  # spatial random forest model
  spmod <- splm(ranger_resid_scaled ~ 1, data = data_train, spcov_type = "exponential",
                local = local)
  
  # predict for ranger models
  preds_ranger <- predict(rf, data = data.frame(data_test))$predictions[, success_column]
  preds_spatial_resid_scaled <- predict(spmod, newdata = data_test, local = local)
  preds_spatial_resid <- preds_spatial_resid_scaled * sqrt(preds_ranger * (1 - preds_ranger))
  preds_ranger_spatial <- preds_ranger + preds_spatial_resid
  preds_ranger_spatial <- pmin(1, preds_ranger_spatial)
  preds_ranger_spatial <- pmax(0, preds_ranger_spatial)
  
  # fit glm model
  # binomial family, so essentially logistic regression
  gmod <- glm(
    formula = EBLL_75 ~ pre1940 + Median_HH_income,
    family = "binomial",
    data = data.frame(data_train)
  ) 
  
  # fir spatial glm model
  spgmod <- spglm(
    formula = EBLL_75 ~ pre1940 + Median_HH_income,
    family = "binomial",
    data = data_train,
    spcov_type = "exponential",
    local = local
  )
  
  # predictions for glm models
  preds_gmod <- predict(gmod, newdata = data_test, type = "response")
  preds_spgmod <- predict(spgmod, newdata = data_test, type = "response", local = local)
  
  # return output
  list(
    obs = as.numeric(as.character(data_test$EBLL_75)),
    pred_ranger = preds_ranger,
    pred = preds_ranger_spatial,
    pred_gmod = preds_gmod,
    pred_spgmod = preds_spgmod
  )
}

#Function for generating model performance statistics
get_statistics <- function(out) {
  
  #observed values from models and predicted values from models
  obs <- as.numeric(as.character(unlist(lapply(out, function(x) x$obs))))
  pred_ranger <- unlist(lapply(out, function(x) x$pred_ranger))
  pred_ranger_spatial <- unlist(lapply(out, function(x) x$pred))
  pred_gmod <- unlist(lapply(out, function(x) x$pred_gmod))
  pred_spgmod <- unlist(lapply(out, function(x) x$pred_spgmod))
  
  #prediction error for each model
  ranger_error <- obs - pred_ranger
  spatial_error <- obs - pred_ranger_spatial
  gmod_error <- obs - pred_gmod
  spgmod_error <- obs - pred_spgmod
  
  # bias
  bias <- c(
    mean(ranger_error),
    mean(spatial_error),
    mean(gmod_error),
    mean(spgmod_error)
  )
  
  # mse
  mse <- c(
    # mse
    mean(ranger_error^2),
    mean(spatial_error^2),
    mean(gmod_error^2),
    mean(spgmod_error^2)
  )
  
  # rmse
  rmse <- sqrt(mse)
  
  # mae
  mae <- c(
    mean(abs(ranger_error)),
    mean(abs(spatial_error)),
    mean(abs(gmod_error)),
    mean(abs(spgmod_error))
  )
  
  # medae
  medae <- c(
    median(abs(ranger_error)),
    median(abs(spatial_error)),
    median(abs(gmod_error)),
    median(abs(spgmod_error))
  )
  
  #auc
  auc <- c(
    unlist(auc(roc(response = obs, predictor = pred_ranger, direction = "<", quiet = TRUE))),
    as.vector(auc(roc(response = obs, predictor = pred_ranger_spatial, direction = "<", quiet = TRUE))),
    as.vector(auc(roc(response = obs, predictor = pred_gmod, direction = "<", quiet = TRUE))),
    as.vector(auc(roc(response = obs, predictor = pred_spgmod, direction = "<", quiet = TRUE)))
  )
  
  #balanced accuracy based on: (Sensitivity + Specificity) / 2
  calculate_balanced_accuracy <- function(obs, pred) {
    # Create a confusion matrix
    cm <- table(obs, pred)
    
    # Calculate recall for each class
    recall_class_0 <- cm[1, 1] / sum(cm[1, ])  # True positive rate for class 0
    recall_class_1 <- cm[2, 2] / sum(cm[2, ])  # True positive rate for class 1
    
    # Calculate balanced accuracy
    balanced_accuracy <- (recall_class_0 + recall_class_1) / 2
    return(balanced_accuracy)
  }
  
  balanced_accuracy <- c(
    calculate_balanced_accuracy(obs, ifelse(pred_ranger >= 0.5, 1, 0)),
    calculate_balanced_accuracy(obs, ifelse(pred_ranger_spatial >= 0.5, 1, 0)),
    calculate_balanced_accuracy(obs, ifelse(pred_gmod >= 0.5, 1, 0)),
    calculate_balanced_accuracy(obs, ifelse(pred_spgmod >= 0.5, 1, 0))
  )
  
  #classification accuracy based on 0.5 probability threshold
  accuracy <- c(
    as.vector(sum(diag(table(obs, 
                             ifelse(pred_ranger >= 0.5, 1, 0)))) / sum(table(obs, ifelse(pred_ranger >= 0.5, 1, 0)))),
    as.vector(sum(diag(table(obs, 
                             ifelse(pred_ranger_spatial >= 0.5, 1, 0)))) / sum(table(obs, ifelse(pred_ranger_spatial >= 0.5, 1, 0)))),
    as.vector(sum(diag(table(obs, 
                             ifelse(pred_gmod >= 0.5, 1, 0)))) / sum(table(obs, ifelse(pred_gmod >= 0.5, 1, 0)))),
    as.vector(sum(diag(table(obs, 
                             ifelse(pred_spgmod >= 0.5, 1, 0)))) / sum(table(obs, ifelse(pred_spgmod >= 0.5, 1, 0))))
  )
  
  type <- c("rf", "rf", "glm", "glm")
  spatial <- c("nonspatial", "spatial", "nonspatial", "spatial")
  
  data.frame(
    type, spatial, bias, mse, rmse, mae, medae, auc, balanced_accuracy, accuracy
  )
  
}

# 10-fold cross validation
# k=10 here
unique_index <- 1:10
MI_spatial_EBLL$index <- sample(rep(unique_index, length.out = NROW(MI_spatial_EBLL)))

# if parallel
nc <- 5
cl <- makeCluster(nc)
clusterEvalQ(cl, {
  library(ranger)
  library(spmodel)
})
out_safely <- parLapply(cl, unique_index, safely(cv), data = MI_spatial_EBLL, local = TRUE)
stopCluster(cl)

# any errors?
sum(sapply(out_safely, function(x) is.null(x$result)))

# find statistics
out <- lapply(out_safely, function(x) x$result)
get_statistics(out)

###MN-----------
# set seed (some randomness in ranger/big data spmodel)
set.seed(0)

# store functions
cv <- function(unique_index, data, local) {
  
  print(unique_index)
  
  # find index
  which_index <- which(data$index == unique_index)
  # # training/test data
  data_train <- data[-which_index, ]
  data_test <- data[which_index, ]
  
  # fit random forest models
  # "regular" random forest ranger model
  rf <- ranger(EBLL_75 ~ pre1940 + pct_renters, 
               data = data.frame(data_train), probability = TRUE)
  
  
  rf_preds <- rf$predictions
  success_column <- which(colnames(rf_preds) == "1")  
  rf_preds_success <- rf_preds[, success_column]
  data_train$ranger_resid <- as.numeric(as.character(data_train$EBLL_75)) - rf_preds_success
  data_train$ranger_resid_scaled <- data_train$ranger_resid / sqrt(rf_preds_success * (1 - rf_preds_success))
  
  # model spatial residuals
  # spatial random forest model
  spmod <- splm(ranger_resid_scaled ~ 1, data = data_train, spcov_type = "exponential",
                local = local)
  
  # predict for ranger models
  preds_ranger <- predict(rf, data = data.frame(data_test))$predictions[, success_column]
  preds_spatial_resid_scaled <- predict(spmod, newdata = data_test, local = local)
  preds_spatial_resid <- preds_spatial_resid_scaled * sqrt(preds_ranger * (1 - preds_ranger))
  preds_ranger_spatial <- preds_ranger + preds_spatial_resid
  preds_ranger_spatial <- pmin(1, preds_ranger_spatial)
  preds_ranger_spatial <- pmax(0, preds_ranger_spatial)
  
  # fit glm model
  # binomial family, so essentially logistic regression
  gmod <- glm(
    formula = EBLL_75 ~ pre1940 + pct_renters, 
    family = "binomial",
    data = data.frame(data_train)
  ) 
  
  # fir spatial glm model
  spgmod <- spglm(
    formula = EBLL_75 ~ pre1940 + pct_renters,  
    family = "binomial",
    data = data_train,
    spcov_type = "exponential",
    local = local
  )
  
  # predictions for glm models
  preds_gmod <- predict(gmod, newdata = data_test, type = "response")
  preds_spgmod <- predict(spgmod, newdata = data_test, type = "response", local = local)
  
  # return output
  list(
    obs = as.numeric(as.character(data_test$EBLL_75)),
    pred_ranger = preds_ranger,
    pred = preds_ranger_spatial,
    pred_gmod = preds_gmod,
    pred_spgmod = preds_spgmod
  )
}

#Function for generating model performance statistics
get_statistics <- function(out) {
  
  #observed values from models and predicted values from models
  obs <- as.numeric(as.character(unlist(lapply(out, function(x) x$obs))))
  pred_ranger <- unlist(lapply(out, function(x) x$pred_ranger))
  pred_ranger_spatial <- unlist(lapply(out, function(x) x$pred))
  pred_gmod <- unlist(lapply(out, function(x) x$pred_gmod))
  pred_spgmod <- unlist(lapply(out, function(x) x$pred_spgmod))
  
  #prediction error for each model
  ranger_error <- obs - pred_ranger
  spatial_error <- obs - pred_ranger_spatial
  gmod_error <- obs - pred_gmod
  spgmod_error <- obs - pred_spgmod
  
  # bias
  bias <- c(
    mean(ranger_error),
    mean(spatial_error),
    mean(gmod_error),
    mean(spgmod_error)
  )
  
  # mse
  mse <- c(
    # mse
    mean(ranger_error^2),
    mean(spatial_error^2),
    mean(gmod_error^2),
    mean(spgmod_error^2)
  )
  
  # rmse
  rmse <- sqrt(mse)
  
  # mae
  mae <- c(
    mean(abs(ranger_error)),
    mean(abs(spatial_error)),
    mean(abs(gmod_error)),
    mean(abs(spgmod_error))
  )
  
  # medae
  medae <- c(
    median(abs(ranger_error)),
    median(abs(spatial_error)),
    median(abs(gmod_error)),
    median(abs(spgmod_error))
  )
  
  #auc
  auc <- c(
    unlist(auc(roc(response = obs, predictor = pred_ranger, direction = "<", quiet = TRUE))),
    as.vector(auc(roc(response = obs, predictor = pred_ranger_spatial, direction = "<", quiet = TRUE))),
    as.vector(auc(roc(response = obs, predictor = pred_gmod, direction = "<", quiet = TRUE))),
    as.vector(auc(roc(response = obs, predictor = pred_spgmod, direction = "<", quiet = TRUE)))
  )
  
  #balanced accuracy based on: (Sensitivity + Specificity) / 2
  calculate_balanced_accuracy <- function(obs, pred) {
    # Create a confusion matrix
    cm <- table(obs, pred)
    
    # Calculate recall for each class
    recall_class_0 <- cm[1, 1] / sum(cm[1, ])  # True positive rate for class 0
    recall_class_1 <- cm[2, 2] / sum(cm[2, ])  # True positive rate for class 1
    
    # Calculate balanced accuracy
    balanced_accuracy <- (recall_class_0 + recall_class_1) / 2
    return(balanced_accuracy)
  }
  
  balanced_accuracy <- c(
    calculate_balanced_accuracy(obs, ifelse(pred_ranger >= 0.5, 1, 0)),
    calculate_balanced_accuracy(obs, ifelse(pred_ranger_spatial >= 0.5, 1, 0)),
    calculate_balanced_accuracy(obs, ifelse(pred_gmod >= 0.5, 1, 0)),
    calculate_balanced_accuracy(obs, ifelse(pred_spgmod >= 0.5, 1, 0))
  )
  
  #classification accuracy based on 0.5 probability threshold
  accuracy <- c(
    as.vector(sum(diag(table(obs, 
                             ifelse(pred_ranger >= 0.5, 1, 0)))) / sum(table(obs, ifelse(pred_ranger >= 0.5, 1, 0)))),
    as.vector(sum(diag(table(obs, 
                             ifelse(pred_ranger_spatial >= 0.5, 1, 0)))) / sum(table(obs, ifelse(pred_ranger_spatial >= 0.5, 1, 0)))),
    as.vector(sum(diag(table(obs, 
                             ifelse(pred_gmod >= 0.5, 1, 0)))) / sum(table(obs, ifelse(pred_gmod >= 0.5, 1, 0)))),
    as.vector(sum(diag(table(obs, 
                             ifelse(pred_spgmod >= 0.5, 1, 0)))) / sum(table(obs, ifelse(pred_spgmod >= 0.5, 1, 0))))
  )
  
  type <- c("rf", "rf", "glm", "glm")
  spatial <- c("nonspatial", "spatial", "nonspatial", "spatial")
  
  data.frame(
    type, spatial, bias, mse, rmse, mae, medae, auc, 
    balanced_accuracy, accuracy
  )
  
}

# 10-fold cross validation
# k=10 here
unique_index <- 1:10
MN_spatial_EBLL_50$index <- sample(rep(unique_index, length.out = NROW(MN_spatial_EBLL_50)))

# if parallel
nc <- 5
cl <- makeCluster(nc)
clusterEvalQ(cl, {
  library(ranger)
  library(spmodel)
})
out_safely <- parLapply(cl, unique_index, safely(cv), data = MN_spatial_EBLL_50, local = TRUE)
stopCluster(cl)

# any errors?
sum(sapply(out_safely, function(x) is.null(x$result)))

# find statistics
out <- lapply(out_safely, function(x) x$result)
get_statistics(out)

###OH-----------
# set seed (some randomness in ranger/big data spmodel)
set.seed(0)

# store functions
cv <- function(unique_index, data, local) {
  
  print(unique_index)
  
  # find index
  which_index <- which(data$index == unique_index)
  # # training/test data
  data_train <- data[-which_index, ]
  data_test <- data[which_index, ]
  
  # fit random forest models
  # "regular" random forest ranger model
  rf <- ranger(EBLL_75 ~  pct_homes_vacant + pre1940 + 
                  Median_HH_income  + 
                  pct_renters,
               data = data.frame(data_train), probability = TRUE)
  
  
  rf_preds <- rf$predictions
  success_column <- which(colnames(rf_preds) == "1")  
  rf_preds_success <- rf_preds[, success_column]
  data_train$ranger_resid <- as.numeric(as.character(data_train$EBLL_75)) - rf_preds_success
  data_train$ranger_resid_scaled <- data_train$ranger_resid / sqrt(rf_preds_success * (1 - rf_preds_success))
  
  # model spatial residuals
  # spatial random forest model
  spmod <- splm(ranger_resid_scaled ~ 1, data = data_train, spcov_type = "exponential",
                local = local)
  
  # predict for ranger models
  preds_ranger <- predict(rf, data = data.frame(data_test))$predictions[, success_column]
  preds_spatial_resid_scaled <- predict(spmod, newdata = data_test, local = local)
  preds_spatial_resid <- preds_spatial_resid_scaled * sqrt(preds_ranger * (1 - preds_ranger))
  preds_ranger_spatial <- preds_ranger + preds_spatial_resid
  preds_ranger_spatial <- pmin(1, preds_ranger_spatial)
  preds_ranger_spatial <- pmax(0, preds_ranger_spatial)
  
  # fit glm model
  # binomial family, so essentially logistic regression
  gmod <- glm(
    formula = EBLL_75 ~  pct_homes_vacant + pre1940 + 
      Median_HH_income  +  
      pct_renters,
    family = "binomial",
    data = data.frame(data_train)
  ) 
  
  # fir spatial glm model
  spgmod <- spglm(
    formula = EBLL_75 ~  pct_homes_vacant + pre1940 + 
      Median_HH_income  + 
      pct_renters,
    family = "binomial",
    data = data_train,
    spcov_type = "exponential",
    local = local
  )
  
  # predictions for glm models
  preds_gmod <- predict(gmod, newdata = data_test, type = "response")
  preds_spgmod <- predict(spgmod, newdata = data_test, type = "response", local = local)
  
  # return output
  list(
    obs = as.numeric(as.character(data_test$EBLL_75)),
    pred_ranger = preds_ranger,
    pred = preds_ranger_spatial,
    pred_gmod = preds_gmod,
    pred_spgmod = preds_spgmod
  )
}

#Function for generating model performance statistics
get_statistics <- function(out) {
  
  #observed values from models and predicted values from models
  obs <- as.numeric(as.character(unlist(lapply(out, function(x) x$obs))))
  pred_ranger <- unlist(lapply(out, function(x) x$pred_ranger))
  pred_ranger_spatial <- unlist(lapply(out, function(x) x$pred))
  pred_gmod <- unlist(lapply(out, function(x) x$pred_gmod))
  pred_spgmod <- unlist(lapply(out, function(x) x$pred_spgmod))
  
  #prediction error for each model
  ranger_error <- obs - pred_ranger
  spatial_error <- obs - pred_ranger_spatial
  gmod_error <- obs - pred_gmod
  spgmod_error <- obs - pred_spgmod
  
  # bias
  bias <- c(
    mean(ranger_error),
    mean(spatial_error),
    mean(gmod_error),
    mean(spgmod_error)
  )
  
  # mse
  mse <- c(
    # mse
    mean(ranger_error^2),
    mean(spatial_error^2),
    mean(gmod_error^2),
    mean(spgmod_error^2)
  )
  
  # rmse
  rmse <- sqrt(mse)
  
  # mae
  mae <- c(
    mean(abs(ranger_error)),
    mean(abs(spatial_error)),
    mean(abs(gmod_error)),
    mean(abs(spgmod_error))
  )
  
  # medae
  medae <- c(
    median(abs(ranger_error)),
    median(abs(spatial_error)),
    median(abs(gmod_error)),
    median(abs(spgmod_error))
  )
  
  #auc
  auc <- c(
    unlist(auc(roc(response = obs, predictor = pred_ranger, direction = "<", quiet = TRUE))),
    as.vector(auc(roc(response = obs, predictor = pred_ranger_spatial, direction = "<", quiet = TRUE))),
    as.vector(auc(roc(response = obs, predictor = pred_gmod, direction = "<", quiet = TRUE))),
    as.vector(auc(roc(response = obs, predictor = pred_spgmod, direction = "<", quiet = TRUE)))
  )
  
  #balanced accuracy based on: (Sensitivity + Specificity) / 2
  calculate_balanced_accuracy <- function(obs, pred) {
    # Create a confusion matrix
    cm <- table(obs, pred)
    
    # Calculate recall for each class
    recall_class_0 <- cm[1, 1] / sum(cm[1, ])  # True positive rate for class 0
    recall_class_1 <- cm[2, 2] / sum(cm[2, ])  # True positive rate for class 1
    
    # Calculate balanced accuracy
    balanced_accuracy <- (recall_class_0 + recall_class_1) / 2
    return(balanced_accuracy)
  }
  
  balanced_accuracy <- c(
    calculate_balanced_accuracy(obs, ifelse(pred_ranger >= 0.5, 1, 0)),
    calculate_balanced_accuracy(obs, ifelse(pred_ranger_spatial >= 0.5, 1, 0)),
    calculate_balanced_accuracy(obs, ifelse(pred_gmod >= 0.5, 1, 0)),
    calculate_balanced_accuracy(obs, ifelse(pred_spgmod >= 0.5, 1, 0))
  )
  
  #classification accuracy based on 0.5 probability threshold
  accuracy <- c(
    as.vector(sum(diag(table(obs, 
                             ifelse(pred_ranger >= 0.5, 1, 0)))) / sum(table(obs, ifelse(pred_ranger >= 0.5, 1, 0)))),
    as.vector(sum(diag(table(obs, 
                             ifelse(pred_ranger_spatial >= 0.5, 1, 0)))) / sum(table(obs, ifelse(pred_ranger_spatial >= 0.5, 1, 0)))),
    as.vector(sum(diag(table(obs, 
                             ifelse(pred_gmod >= 0.5, 1, 0)))) / sum(table(obs, ifelse(pred_gmod >= 0.5, 1, 0)))),
    as.vector(sum(diag(table(obs, 
                             ifelse(pred_spgmod >= 0.5, 1, 0)))) / sum(table(obs, ifelse(pred_spgmod >= 0.5, 1, 0))))
  )
  
  type <- c("rf", "rf", "glm", "glm")
  spatial <- c("nonspatial", "spatial", "nonspatial", "spatial")
  
  data.frame(
    type, spatial, bias, mse, rmse, mae, medae, auc, 
    balanced_accuracy, accuracy
  )
  
}

# 10-fold cross validation
# k=10 here
unique_index <- 1:10
OH_spatial_EBLL$index <- sample(rep(unique_index, length.out = NROW(OH_spatial_EBLL)))

# if parallel
nc <- 5
cl <- makeCluster(nc)
clusterEvalQ(cl, {
  library(ranger)
  library(spmodel)
})
out_safely <- parLapply(cl, unique_index, safely(cv), data = OH_spatial_EBLL, local = TRUE)
stopCluster(cl)

# any errors?
sum(sapply(out_safely, function(x) is.null(x$result)))

# find statistics
out <- lapply(out_safely, function(x) x$result)
get_statistics(out)

#Final spatial glm models------------
#for each state and all states, no training/testing data or cross validation
#Running local = FALSE for the most computationally accurate models

##CA-----
#Ensure coordinates are in a projected coordinate system for the most accurate final model
CA_spatial_EBLL_50 <- st_transform(CA_spatial_EBLL_50, 3857)
spgmodCA <- spglm(
  formula = EBLL_75 ~ pct_homes_vacant  + 
    pct_home_pre1980 + pre1940  + nat_US_citizen + 
    pct_renters, 
  family = "binomial",
  data = CA_spatial_EBLL_50,
  spcov_type = "exponential",
  local = FALSE
)

#save it
saveRDS(spgmodCA, 
        file = "CA_spatial_EBLL_50_model_final_2.rds")

##WI------------
#Ensure coordinates are in a projected coordinate system for the most accurate final model
WI_spatial_EBLL_50 <- st_transform(WI_spatial_EBLL_50, 3857)

spgmodWI <- spglm(
  formula = EBLL_75 ~ pct_home_pre1980 +
    pct_homes_vacant  + pre1940 + Median_HH_income + 
    pct_renters, 
  family = "binomial",
  data = WI_spatial_EBLL_50,
  spcov_type = "exponential",
  local = FALSE
)

#save it
saveRDS(spgmodWI, 
        file = "WI_spatial_EBLL_50_model_final_2.rds")

##MI---------------
#Ensure coordinates are in a projected coordinate system for the most accurate final model
MI_spatial_EBLL <- st_transform(MI_spatial_EBLL, 3857)
spgmodMI <- spglm(
  formula = EBLL_75 ~  pre1940 + Median_HH_income,
  family = "binomial",
  data = MI_spatial_EBLL,
  spcov_type = "exponential",
  local = FALSE
)

#save it
saveRDS(spgmodMI, 
        file = "MI_spatial_EBLL_50_model_final_2.rds")

##MN-----------------
#Ensure coordinates are in a projected coordinate system for the most accurate final model
MN_spatial_EBLL_50 <- st_transform(MN_spatial_EBLL_50, 3857)
spgmodMN <- spglm(
  formula = EBLL_75 ~  pre1940 + 
    pct_renters,  
  family = "binomial",
  data = MN_spatial_EBLL_50,
  spcov_type = "exponential",
  local = FALSE
)

#save it
saveRDS(spgmodMN, 
        file = "MN_spatial_EBLL_50_model_final_2.rds")

##OH-----------------
#Ensure coordinates are in a projected coordinate system for the most accurate final model
OH_spatial_EBLL <- st_transform(OH_spatial_EBLL, 3857)
spgmodOH <- spglm(
  formula = EBLL_75 ~ pct_homes_vacant + pre1940 + 
    Median_HH_income  + 
    pct_renters,
  family = "binomial",
  data = OH_spatial_EBLL,
  spcov_type = "exponential",
  local = FALSE
)

#save it
saveRDS(spgmodOH, 
        file = "OH_spatial_EBLL_50_model_final_2.rds")

#Odds ratio calculations/plots for the final models----------

#Load in the final models
#With race variables and not taking VIF/multicollinearity into consideration
WI_spatial_EBLL_50_model_final <- readRDS("~/Research/State_BLL_Data/WI_spatial_EBLL_50_model_final.rds")
MI_spatial_EBLL_50_model_final <- readRDS("~/Research/State_BLL_Data/MI_spatial_EBLL_50_model_final.rds")
MN_spatial_EBLL_50_model_final <- readRDS("~/Research/State_BLL_Data/MN_spatial_EBLL_50_model_final.rds")
OH_spatial_EBLL_50_model_final <- readRDS("~/Research/State_BLL_Data/OH_spatial_EBLL_50_model_final.rds")
CA_spatial_EBLL_50_model_final <- readRDS("~/Research/State_BLL_Data/CA_spatial_EBLL_50_model_final.rds")

#Excluding race variables and highly collinear variables (calculated in code sections below)
WI_spatial_EBLL_50_model_final_1 <- readRDS("~/Research/State_BLL_Data/WI_spatial_EBLL_50_model_final_1.rds")
MI_spatial_EBLL_50_model_final_1 <- readRDS("~/Research/State_BLL_Data/MI_spatial_EBLL_50_model_final_1.rds")
MN_spatial_EBLL_50_model_final_1 <- readRDS("~/Research/State_BLL_Data/MN_spatial_EBLL_50_model_final_1.rds")
OH_spatial_EBLL_50_model_final_1 <- readRDS("~/Research/State_BLL_Data/OH_spatial_EBLL_50_model_final_1.rds")
CA_spatial_EBLL_50_model_final_1 <- readRDS("~/Research/State_BLL_Data/CA_spatial_EBLL_50_model_final_1.rds")


##CA----
#calculate odds ratio and 95% confidence interval for each predictor variable 
ORCA <- 
  data.frame(exp(cbind(Odds_Ratio = coef(CA_spatial_EBLL_50_model_final_2), confint(CA_spatial_EBLL_50_model_final_2))))

# apply row.name function to get the names of the rows
# Convert into a variable column
ORCA$Variables <- row.names(ORCA) 

#Coefficients plots
CA_OR_plot <- ggplot(data = filter(ORCA, Variables !="(Intercept)"),
       mapping = aes(x = Variables, 
                     y = Odds_Ratio, ymin = X2.5.., ymax = X97.5..,
                     colour = Variables)) +
  coord_flip() + 
  geom_hline(yintercept = 1, linetype = "dashed") +
  geom_pointrange()+theme_bw()+ ylab("\nOdds Ratio")+
  theme(legend.position = "none")+xlab("")

##WI----
#calculate odds ratio and 95% confidence interval for each predictor variable 
ORWI <- data.frame(exp(cbind(Odds_Ratio = coef(WI_spatial_EBLL_50_model_final_2), confint(WI_spatial_EBLL_50_model_final_2))))

# apply row.name function to get the names of the rows
# Convert into a variable column
ORWI$Variables <- row.names(ORWI) 

#Coefficients plots
WI_OR_plot <- ggplot(data = filter(ORWI, Variables !="(Intercept)"),
       mapping = aes(x = Variables, 
                     y = Odds_Ratio, ymin = X2.5.., ymax = X97.5..,
                     colour = Variables)) +
  coord_flip() + 
  geom_hline(yintercept = 1, linetype = "dashed") +
  geom_pointrange()+theme_bw()+ ylab("\nOdds Ratio")+
  theme(legend.position = "none")+xlab("Predictive Variables\n")

##MI----
#calculate odds ratio and 95% confidence interval for each predictor variable 
ORMI <- data.frame(exp(cbind(Odds_Ratio = coef(MI_spatial_EBLL_50_model_final_2), 
                             confint(MI_spatial_EBLL_50_model_final_2))))

# apply row.name function to get the names of the rows
# Convert into a variable column
ORMI$Variables <- row.names(ORMI) 

#Coefficients plots
MI_OR_plot <- ggplot(data = filter(ORMI, Variables !="(Intercept)"),
       mapping = aes(x = Variables, 
                     y = Odds_Ratio, ymin = X2.5.., ymax = X97.5..,
                     colour = Variables)) +
  coord_flip() + 
  geom_hline(yintercept = 1, linetype = "dashed") +
  geom_pointrange()+theme_bw()+ ylab("")+
  theme(legend.position = "none")+xlab("")

##MN----
#calculate odds ratio and 95% confidence interval for each predictor variable 
ORMN <- data.frame(exp(cbind(Odds_Ratio = coef(MN_spatial_EBLL_50_model_final_2), 
                             confint(MN_spatial_EBLL_50_model_final_2))))

# apply row.name function to get the names of the rows
# Convert into a variable column
ORMN$Variables <- row.names(ORMN) 

#Coefficients plots
MN_OR_plot <- ggplot(data = filter(ORMN, Variables !="(Intercept)"),
       mapping = aes(x = Variables, 
                     y = Odds_Ratio, ymin = X2.5.., ymax = X97.5..,
                     colour = Variables)) +
  coord_flip() + 
  geom_hline(yintercept = 1, linetype = "dashed") +
  geom_pointrange()+theme_bw()+ ylab("\nOdds Ratio")+
  theme(legend.position = "none")+xlab("")

##OH----
#calculate odds ratio and 95% confidence interval for each predictor variable 
OROH <- data.frame(exp(cbind(Odds_Ratio = coef(OH_spatial_EBLL_50_model_final_2), 
                             confint(OH_spatial_EBLL_50_model_final_2))))

# apply row.name function to get the names of the rows
# Convert into a variable column
OROH$Variables <- row.names(OROH) 

#Coefficients plots
OH_OR_plot <- ggplot(data = filter(OROH, Variables !="(Intercept)"),
       mapping = aes(x = Variables, 
                     y = Odds_Ratio, ymin = X2.5.., ymax = X97.5..,
                     colour = Variables)) +
  coord_flip() + 
  geom_hline(yintercept = 1, linetype = "dashed") +
  geom_pointrange()+theme_bw()+ ylab("")+
  theme(legend.position = "none")+xlab("Predictive Variables\n")

##Five states plotted together as one, multi-panel figure-----------
library(ggpubr)
Combined <- ggarrange(
  OH_OR_plot, MI_OR_plot, MN_OR_plot,
  WI_OR_plot,  CA_OR_plot, labels = c("OH", "MI","MN","WI",
                                                    "CA"),
  common.legend = TRUE, legend = "none"
)

pdf("EBLL_rate_models_ORs_states_2.pdf",width=10, height=6)
Combined
dev.off()

jpeg("EBLL_rate_models_ORs_states_2.jpeg",width=10, height=6, units='in', res=500)
Combined
dev.off()

#Predictions for census tracts that contain no EBLL data, for each state----------
#Load in RDS files of census tract predictor variable data, which includes geometry of the tracts
#into the global environment (from same working directory as R code file)
#Upload/use RDS files of the final predictive models 
#if they're not already loaded into the global environment

##CA predictions-------
#Check for NA values in predictor variable df
colSums(is.na(CA_pred_tracts[,c('pct_asian',   'pct_hispanic' , 
                                  'pct_homes_vacant' , 'pct_home_pre1980' , 
                                  'pre1940', 
                                  'nat_US_citizen', 'pct_renters')]))

# make predictions on remaining census tracts that do not have measured EBLL rate data
# make sure there is no missing data
CA_pred_tracts_2 <- na.omit(CA_pred_tracts[,c('pct_asian', 'pct_hispanic' , 
                                               'pct_homes_vacant' , 'pct_home_pre1980' , 
                                              'pre1940', 
                                              'nat_US_citizen', 'pct_renters')])

CA_pred_tracts_2$preds <- 
  predict(CA_spatial_EBLL_50_model_final_1, newdata = CA_pred_tracts_2, 
          type = "response",
          local = FALSE)

#Save as an RDS file
saveRDS(CA_pred_tracts_2, 
        file = "CA_prediction_tracts_final_1.rds")

#Export as a csv file
write.csv(CA_pred_tracts_2, "CA_prediction_tracts_final_1.csv")

##MI predictions-------
#Check for NA values in predictor variable df
colSums(is.na(MI_pred_tracts[,c('pct_asian', 'pct_black', 'pct_hispanic', 
                                  'pct_home_pre1950', 
                                'pre1940', 'Median_HH_income')]))

# make predictions on remaining census tracts that do not have measured EBLL rate data
# make sure there is no missing data
MI_pred_tracts_2 <- na.omit(MI_pred_tracts[,c('pct_asian', 'pct_black', 'pct_hispanic', 
                                             'pct_home_pre1950',  
                                             'pre1940', 'Median_HH_income')])

MI_pred_tracts_2$preds <- 
  predict(MI_spatial_EBLL_50_model_final_1, newdata = MI_pred_tracts_2, 
          type = "response",
          local = FALSE)

#Save as an RDS file
saveRDS(MI_pred_tracts_2, 
        file = "MI_prediction_tracts_final_1.rds")

#Export as a csv file
write.csv(MI_pred_tracts_2, "MI_prediction_tracts_final_1.csv")

##MN predictions-------
#Check for NA values in predictor variable df
colSums(is.na(MN_pred_tracts[,c('pct_asian', 'pct_hispanic', 'pre1940',  
                                   'pct_renters')]))

# make predictions on remaining census tracts that do not have measured EBLL rate data
# make sure there is no missing data
MN_pred_tracts_2 <- na.omit(MN_pred_tracts[,c('pct_asian', 'pct_hispanic', 'pre1940',  
                                               'pct_renters')])

MN_pred_tracts_2$preds <- 
  predict(MN_spatial_EBLL_50_model_final_1, newdata = MN_pred_tracts_2, 
          type = "response",
          local = FALSE)

#Save as an RDS file
saveRDS(MN_pred_tracts_2, 
        file = "MN_prediction_tracts_final_1.rds")

#Export as a csv file
write.csv(MN_pred_tracts_2, "MN_prediction_tracts_final_1.csv")

##OH predictions-------
#Check for NA values in predictor variable df
colSums(is.na(OH_pred_tracts[,c('pct_white', 
                                  'pct_homes_vacant', 'pct_home_pre1960',
                                'pre1940', 'Median_HH_income', 'pct_renters')]))

# make predictions on remaining census tracts that do not have measured EBLL rate data
# make sure there is no missing data
OH_pred_tracts_2 <- na.omit(OH_pred_tracts[,c('pct_white', 
                                              'pct_homes_vacant', 'pct_home_pre1960',
                                              'pre1940', 'Median_HH_income', 
                                             'pct_renters')])

OH_pred_tracts_2$preds <- 
  predict(OH_spatial_EBLL_50_model_final_1, newdata = OH_pred_tracts_2, 
          type = "response",
          local = FALSE)

#Save as an RDS file
saveRDS(OH_pred_tracts_2, 
        file = "OH_prediction_tracts_final_1.rds")

#Export as a csv file
write.csv(OH_pred_tracts_2, "OH_prediction_tracts_final_1.csv")

##WI predictions-------
#Check for NA values in predictor variable df
colSums(is.na(WI_pred_tracts[,c('pct_black',  'pct_homes_vacant',
                                  'pct_home_pre1980','pre1940','Median_HH_income',
                                  'pct_renters')]))

# make predictions on remaining census tracts that do not have measured EBLL rate data
# make sure there is no missing data
WI_pred_tracts_2 <- na.omit(WI_pred_tracts[,c('pct_black', 'pct_homes_vacant',
                                              'pct_home_pre1980','pre1940','Median_HH_income',
                                              'pct_renters')])

WI_pred_tracts_2$preds <- 
  predict(WI_spatial_EBLL_50_model_final_1, newdata = WI_pred_tracts_2, 
          type = "response",
          local = FALSE)

#Save as an RDS file
saveRDS(WI_pred_tracts_2, 
        file = "WI_prediction_tracts_final_1.rds")

#Export as a csv file
write.csv(WI_pred_tracts_2, "WI_prediction_tracts_final_1.csv")

#Adjust final models based on VIFs and covariance with predictive variables--------------

##VIF calculations--------
library(car)
library(corrplot)

# Calculating VIF
#CA
vif_CA <- vif(CA_spatial_EBLL_50_model_final_1 )
vif_CA
#WI
vif_WI <- vif(WI_spatial_EBLL_50_model_final_1)
vif_WI
#MN
vif_MN <- vif(MN_spatial_EBLL_50_model_final_1)
vif_MN
#MI
vif_MI <- vif(MI_spatial_EBLL_50_model_final_1)
vif_MI
#OH
vif_OH <- vif(OH_spatial_EBLL_50_model_final_1)
vif_OH


## Correlation coefficients between final model variables--------
#CA
CA_model_cor <- data.frame(CA_spatial_EBLL_50[,c(1:9)])
CA_model_cor <- CA_model_cor[,-c(10)]
CA_cor <- cor(CA_model_cor, method = "spearman")
# Visualizing the correlation matrix
# Create a correlation heatmap
corrplot(
  CA_cor,
  method = "color",
  type = "upper",
  tl.cex = 0.7,
  tl.col = "black",
  tl.srt = 45,
  addCoef.col = "black",
  title = "\nCA Spearman Correlation Heatmap"
)

#MN
MN_model_cor <- data.frame(MN_spatial_EBLL_50[,c(1:5)])
MN_model_cor <- MN_model_cor[,-c(6)]
MN_cor <- cor(MN_model_cor, method = "spearman")
# Visualizing the correlation matrix
# Create a correlation heatmap
corrplot(
  MN_cor,
  method = "color",
  type = "upper",
  tl.cex = 0.7,
  tl.col = "black",
  tl.srt = 45,
  addCoef.col = "black",
  title = "\nMN Spearman Correlation Heatmap"
)

#WI
WI_model_cor <- data.frame(WI_spatial_EBLL_50[,c(1:8)])
WI_model_cor <- WI_model_cor[,-c(9)]
WI_cor <- cor(WI_model_cor, method = "spearman")
# Visualizing the correlation matrix
# Create a correlation heatmap
corrplot(
  WI_cor,
  method = "color",
  type = "upper",
  tl.cex = 0.7,
  tl.col = "black",
  tl.srt = 45,
  addCoef.col = "black",
  title = "\nWI Spearman Correlation Heatmap"
)

#MI
MI_model_cor <- data.frame(MI_spatial_EBLL[,c(1:8)])
MI_model_cor <- MI_model_cor[,-c(9)]
MI_cor <- cor(MI_model_cor, method = "spearman")
# Visualizing the correlation matrix
# Create a correlation heatmap
corrplot(
  MI_cor,
  method = "color",
  type = "upper",
  tl.cex = 0.7,
  tl.col = "black",
  tl.srt = 45,
  addCoef.col = "black",
  title = "\nMI Spearman Correlation Heatmap"
)

#OH
OH_model_cor <- data.frame(OH_spatial_EBLL[,c(1:9)])
OH_model_cor <- OH_model_cor[,-c(10)]
OH_cor <- cor(OH_model_cor, method = "spearman")
# Visualizing the correlation matrix
# Create a correlation heatmap
corrplot(
  OH_cor,
  method = "color",
  type = "upper",
  tl.cex = 0.7,
  tl.col = "black",
  tl.srt = 45,
  addCoef.col = "black",
  title = "\nOH Spearman Correlation Heatmap"
)

#Parsimonious model predictions for census tracts with no data for each state----------
#Load in RDS files of census tract predictor variable data, which includes geometry of the tracts
#into the global environment (from same working directory as R code file)
#Upload/use RDS files of the final predictive models 
#if they're not already loaded into the global environment

##CA predictions-------
#Check for NA values in predictor variable df
colSums(is.na(CA_pred_tracts[,c('pct_homes_vacant' , 'pct_home_pre1980' , 
                                'pre1940', 
                                'nat_US_citizen', 'pct_renters')]))

# make predictions on remaining census tracts that do not have measured EBLL rate data
# make sure there is no missing data
CA_pred_tracts_2 <- na.omit(CA_pred_tracts[,c(
                                              'pct_homes_vacant' , 'pct_home_pre1980' , 
                                              'pre1940', 
                                              'nat_US_citizen', 'pct_renters')])

CA_pred_tracts_2$preds <- 
  predict(CA_spatial_EBLL_50_model_final_2, newdata = CA_pred_tracts_2, 
          type = "response",
          local = FALSE)

#Save as an RDS file
saveRDS(CA_pred_tracts_2, 
        file = "CA_prediction_tracts_final_2.rds")

#Export as a csv file
write.csv(CA_pred_tracts_2, "CA_prediction_tracts_final_2.csv")

##MI predictions-------
#Check for NA values in predictor variable df
colSums(is.na(MI_pred_tracts[,c( 
                              
                                'pre1940', 'Median_HH_income')]))

# make predictions on remaining census tracts that do not have measured EBLL rate data
# make sure there is no missing data
MI_pred_tracts_2 <- na.omit(MI_pred_tracts[,c(  
                                              'pre1940', 'Median_HH_income')])

MI_pred_tracts_2$preds <- 
  predict(MI_spatial_EBLL_50_model_final_2, newdata = MI_pred_tracts_2, 
          type = "response",
          local = FALSE)

#Save as an RDS file
saveRDS(MI_pred_tracts_2, 
        file = "MI_prediction_tracts_final_2.rds")

#Export as a csv file
write.csv(MI_pred_tracts_2, "MI_prediction_tracts_final_2.csv")

##MN predictions-------
#Check for NA values in predictor variable df
colSums(is.na(MN_pred_tracts[,c('pre1940',  
                                'pct_renters')]))

# make predictions on remaining census tracts that do not have measured EBLL rate data
# make sure there is no missing data
MN_pred_tracts_2 <- na.omit(MN_pred_tracts[,c('pre1940',  
                                              'pct_renters')])

MN_pred_tracts_2$preds <- 
  predict(MN_spatial_EBLL_50_model_final_2, newdata = MN_pred_tracts_2, 
          type = "response",
          local = FALSE)

#Save as an RDS file
saveRDS(MN_pred_tracts_2, 
        file = "MN_prediction_tracts_final_2.rds")

#Export as a csv file
write.csv(MN_pred_tracts_2, "MN_prediction_tracts_final_2.csv")

##OH predictions-------
#Check for NA values in predictor variable df
colSums(is.na(OH_pred_tracts[,c(
                                'pct_homes_vacant', 
                                'pre1940', 'Median_HH_income', 'pct_renters')]))

# make predictions on remaining census tracts that do not have measured EBLL rate data
# make sure there is no missing data
OH_pred_tracts_2 <- na.omit(OH_pred_tracts[,c(
                                              'pct_homes_vacant', 
                                              'pre1940', 'Median_HH_income', 
                                              'pct_renters')])

OH_pred_tracts_2$preds <- 
  predict(OH_spatial_EBLL_50_model_final_2, newdata = OH_pred_tracts_2, 
          type = "response",
          local = FALSE)

#Save as an RDS file
saveRDS(OH_pred_tracts_2, 
        file = "OH_prediction_tracts_final_2.rds")

#Export as a csv file
write.csv(OH_pred_tracts_2, "OH_prediction_tracts_final_2.csv")

##WI predictions-------
#Check for NA values in predictor variable df
colSums(is.na(WI_pred_tracts[,c('pct_homes_vacant',
                                'pct_home_pre1980','pre1940','Median_HH_income',
                                'pct_renters')]))

# make predictions on remaining census tracts that do not have measured EBLL rate data
# make sure there is no missing data
WI_pred_tracts_2 <- na.omit(WI_pred_tracts[,c('pct_homes_vacant',
                                              'pct_home_pre1980','pre1940','Median_HH_income',
                                              'pct_renters')])

WI_pred_tracts_2$preds <- 
  predict(WI_spatial_EBLL_50_model_final_2, newdata = WI_pred_tracts_2, 
          type = "response",
          local = FALSE)

#Save as an RDS file
saveRDS(WI_pred_tracts_2, 
        file = "WI_prediction_tracts_final_2.rds")

#Export as a csv file
write.csv(WI_pred_tracts_2, "WI_prediction_tracts_final_2.csv")


#MN and WI non-imputed model comparison---------------

##Clean/load the data-----------
#Load in not imputed data
WI_MN_not_imputed <- readRDS("~/Research/State_BLL_Data/EHP Paper BLL Modeling/WI_MN_not_imputed.rds")

#Filter EBLL rate data by state
WI <- filter(WI_MN_not_imputed, State=="WI")
MN <- filter(WI_MN_not_imputed, State=="MN")

#Merge/filter datasets
WI_EBLL <- merge(WI, ACS2021, by="GEOID")
MN_EBLL <- merge(MN, ACS2021, by="GEOID")

#Individual state-level data (WI, MN) filtered for census tracts with >= 50 kids tested
#Filter out census tracts with less than 50 kids tested for EBLLs
WI_EBLL <- filter(WI_EBLL, TESTED >=50)
MN_EBLL <- filter(MN_EBLL, TESTED >=50)

#Make data frames spatial (sf) objects
#Load in spatial census tract data
library(tigris)

# Download 2010 or 2020 census tract boundaries for each state
WI_tracts <- tracts("WI", year=2020)
MN_tracts <- tracts("MN", year=2020)

#Rename GEOID columns
names(WI_tracts)[names(WI_tracts) == "GEOID10"] <- "GEOID"
#Convert GEOID column to type numeric
WI_tracts$GEOID <-
  as.numeric(WI_tracts$GEOID)

#Rename GEOID columns
names(MN_tracts)[names(MN_tracts) == "GEOID10"] <- "GEOID"
#Convert GEOID column to type numeric
MN_tracts$GEOID <-
  as.numeric(MN_tracts$GEOID)

#Merge with state non-spatial data
WI_spatial_EBLL <- merge(WI_EBLL[,c(1,5,7:25)], WI_tracts, by="GEOID")

MN_spatial_EBLL <- merge(MN_EBLL[,c(1,5,7:25)], MN_tracts, by="GEOID")


###WI data cleaning and modeling---------
#summary stats
summary(WI_spatial_EBLL$EBLL_Rate)
# Min. 1st Qu.  Median    Mean  3rd Qu.    Max. 
#0.000   0.480   1.440   2.750   3.395  24.680 

#Add high/low EBLL rate column for logistic regression based on 3rd Quartile value
#Value of 1 is above the 3rd Quartile, or 75th percentile
WI_spatial_EBLL$EBLL_75 <-
  if_else(WI_spatial_EBLL$EBLL_Rate > 3.395, 1, 0)

#Convert that EBLL_75 column to type factor
WI_spatial_EBLL$EBLL_75 <- 
  as.factor(WI_spatial_EBLL$EBLL_75)

#Remove data columns not needed for modeling
WI_spatial_EBLL <- WI_spatial_EBLL[,-c(1:2,22:32)]

#Convert to numeric data
WI_spatial_EBLL_1 <- map_df(WI_spatial_EBLL[,c(1:19)], as.numeric)

#Bind back to spatial data
WI_spatial_EBLL <- cbind(WI_spatial_EBLL[,c(20:21)], WI_spatial_EBLL_1)

#Remove missing data from relevant predictive variables so can run in ranger models for random forest
#(best variables with p <0.05 from non-spatial stepwise logistic regression)
WI_spatial_EBLL <- na.omit(WI_spatial_EBLL[,c("pct_black", "pct_female_hoh",
                                              "pct_homes_vacant","pct_home_pre1980",
                                              "pre1940",
                                              "Median_HH_income", "pct_no_health_insur",
                                              "pct_renters",
                                              "EBLL_75","geometry")])

#Convert the data frames to sf objects
library(sf)
WI_spatial_EBLL <-
  st_as_sf(WI_spatial_EBLL)

###MN data cleaning and modeling------
#summary stats
summary(MN_spatial_EBLL$EBLL_Rate)
#Min. 1st Qu.  Median    Mean 3rd Qu.    Max. 
#0.0000  0.0000  0.0000  0.6573  0.0000  9.6296 


##Actual model comparisons-----------
###WI-----------
# set seed (some randomness in ranger/big data spmodel)
set.seed(0)

# store functions
cv <- function(unique_index, data, local) {
  
  print(unique_index)
  
  # find index
  which_index <- which(data$index == unique_index)
  # # training/test data
  data_train <- data[-which_index, ]
  data_test <- data[which_index, ]
  
  # fit random forest models
  # "regular" random forest ranger model
  rf <- ranger(EBLL_75 ~  pct_home_pre1980 +
                 pct_homes_vacant  + pre1940 + Median_HH_income + 
                 pct_renters,
               data = data.frame(data_train), probability = TRUE)
  
  
  rf_preds <- rf$predictions
  success_column <- which(colnames(rf_preds) == "1")  
  rf_preds_success <- rf_preds[, success_column]
  data_train$ranger_resid <- as.numeric(as.character(data_train$EBLL_75)) - rf_preds_success
  data_train$ranger_resid_scaled <- data_train$ranger_resid / sqrt(rf_preds_success * (1 - rf_preds_success))
  
  # model spatial residuals
  # spatial random forest model
  spmod <- splm(ranger_resid_scaled ~ 1, data = data_train, spcov_type = "exponential",
                local = local)
  
  # predict for ranger models
  preds_ranger <- predict(rf, data = data.frame(data_test))$predictions[, success_column]
  preds_spatial_resid_scaled <- predict(spmod, newdata = data_test, local = local)
  preds_spatial_resid <- preds_spatial_resid_scaled * sqrt(preds_ranger * (1 - preds_ranger))
  preds_ranger_spatial <- preds_ranger + preds_spatial_resid
  preds_ranger_spatial <- pmin(1, preds_ranger_spatial)
  preds_ranger_spatial <- pmax(0, preds_ranger_spatial)
  
  # fit glm model
  # binomial family, so essentially logistic regression
  gmod <- glm(
    formula = EBLL_75 ~ pct_home_pre1980 +
      pct_homes_vacant  + pre1940 + Median_HH_income + 
      pct_renters,
    family = "binomial",
    data = data.frame(data_train)
  ) 
  
  # fir spatial glm model
  spgmod <- spglm(
    formula = EBLL_75 ~ pct_home_pre1980 +
      pct_homes_vacant + pre1940 + Median_HH_income + 
      pct_renters, 
    family = "binomial",
    data = data_train,
    spcov_type = "exponential",
    local = local
  )
  
  # predictions for glm models
  preds_gmod <- predict(gmod, newdata = data_test, type = "response")
  preds_spgmod <- predict(spgmod, newdata = data_test, type = "response", local = local)
  
  # return output
  list(
    obs = as.numeric(as.character(data_test$EBLL_75)),
    pred_ranger = preds_ranger,
    pred = preds_ranger_spatial,
    pred_gmod = preds_gmod,
    pred_spgmod = preds_spgmod
  )
}

#Function for generating model performance statistics
get_statistics <- function(out) {
  
  #observed values from models and predicted values from models
  obs <- as.numeric(as.character(unlist(lapply(out, function(x) x$obs))))
  pred_ranger <- unlist(lapply(out, function(x) x$pred_ranger))
  pred_ranger_spatial <- unlist(lapply(out, function(x) x$pred))
  pred_gmod <- unlist(lapply(out, function(x) x$pred_gmod))
  pred_spgmod <- unlist(lapply(out, function(x) x$pred_spgmod))
  
  #prediction error for each model
  ranger_error <- obs - pred_ranger
  spatial_error <- obs - pred_ranger_spatial
  gmod_error <- obs - pred_gmod
  spgmod_error <- obs - pred_spgmod
  
  # bias
  bias <- c(
    mean(ranger_error),
    mean(spatial_error),
    mean(gmod_error),
    mean(spgmod_error)
  )
  
  # mse
  mse <- c(
    # mse
    mean(ranger_error^2),
    mean(spatial_error^2),
    mean(gmod_error^2),
    mean(spgmod_error^2)
  )
  
  # rmse
  rmse <- sqrt(mse)
  
  # mae
  mae <- c(
    mean(abs(ranger_error)),
    mean(abs(spatial_error)),
    mean(abs(gmod_error)),
    mean(abs(spgmod_error))
  )
  
  # medae
  medae <- c(
    median(abs(ranger_error)),
    median(abs(spatial_error)),
    median(abs(gmod_error)),
    median(abs(spgmod_error))
  )
  
  #auc
  auc <- c(
    unlist(auc(roc(response = obs, predictor = pred_ranger, direction = "<", quiet = TRUE))),
    as.vector(auc(roc(response = obs, predictor = pred_ranger_spatial, direction = "<", quiet = TRUE))),
    as.vector(auc(roc(response = obs, predictor = pred_gmod, direction = "<", quiet = TRUE))),
    as.vector(auc(roc(response = obs, predictor = pred_spgmod, direction = "<", quiet = TRUE)))
  )
  
  #classification accuracy based on 0.5 probability threshold
  accuracy <- c(
    as.vector(sum(diag(table(obs, 
                             ifelse(pred_ranger >= 0.5, 1, 0)))) / sum(table(obs, ifelse(pred_ranger >= 0.5, 1, 0)))),
    as.vector(sum(diag(table(obs, 
                             ifelse(pred_ranger_spatial >= 0.5, 1, 0)))) / sum(table(obs, ifelse(pred_ranger_spatial >= 0.5, 1, 0)))),
    as.vector(sum(diag(table(obs, 
                             ifelse(pred_gmod >= 0.5, 1, 0)))) / sum(table(obs, ifelse(pred_gmod >= 0.5, 1, 0)))),
    as.vector(sum(diag(table(obs, 
                             ifelse(pred_spgmod >= 0.5, 1, 0)))) / sum(table(obs, ifelse(pred_spgmod >= 0.5, 1, 0))))
  )
  
  type <- c("rf", "rf", "glm", "glm")
  spatial <- c("nonspatial", "spatial", "nonspatial", "spatial")
  
  data.frame(
    type, spatial, bias, mse, rmse, mae, medae, auc, accuracy
  )
  
}

# 10-fold cross validation
# k=10 here
unique_index <- 1:10
WI_spatial_EBLL$index <- sample(rep(unique_index, length.out = NROW(WI_spatial_EBLL)))

# if parallel
nc <- 5
cl <- makeCluster(nc)
clusterEvalQ(cl, {
  library(ranger)
  library(spmodel)
})
out_safely <- parLapply(cl, unique_index, safely(cv), data = WI_spatial_EBLL, 
                        local = TRUE)
stopCluster(cl)

# any errors?
sum(sapply(out_safely, function(x) is.null(x$result)))

# find statistics
out <- lapply(out_safely, function(x) x$result)
get_statistics(out)