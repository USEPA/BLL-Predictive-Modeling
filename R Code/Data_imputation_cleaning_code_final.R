#Load in packages needed for data imputation
library(mice)
library(tidyverse)
library(readxl)
library(cowplot)

#Import the data
States_Combined_EBLLs_tract <- 
  read_excel("~/Research/State_BLL_Data/States_Combined_EBLLs_tract.xlsx", 
                                          sheet = "EBLLs_all_states")

#Convert to numeric data
States_Combined_EBLLs_tract$EBLL_Count <-
  as.numeric(States_Combined_EBLLs_tract$EBLL_Count)
States_Combined_EBLLs_tract$EBLL_Rate <-
  as.numeric(States_Combined_EBLLs_tract$EBLL_Rate)


##data imputation of values 1-4 only---------
#load in libraries
library(dplyr)
library(tidyr)

#Filter for just WI and MN because they have the data suppression issue 
WI_MN_imputed <- filter(States_Combined_EBLLs_tract, State=="WI" |
                          State=="MN")


#function for randomly imputing EBLL count data of values 1-4 for tracts with suppressed data
#Note that the function does not take into account the assoc_var ("TESTED") in its current form; 
#it simply fills the missing "EBLL_Count" values with random numbers within the specified range of 1-4
impute_missing <- function(data, target_var, assoc_var, range_min, range_max) {
  data %>%
    mutate(
      !!target_var := ifelse(
        is.na(!!sym(target_var)),
        sample(seq(range_min, range_max), sum(is.na(!!sym(target_var))), replace = TRUE),
        !!sym(target_var)
      )
    )
}

WI_MN_imputed_final <- 
  impute_missing(WI_MN_imputed, "EBLL_Count", "TESTED", 1, 4)

#Recalculate EBLL rates with new, imputed EBLL count data
WI_MN_imputed_final$EBLL_Rate <- WI_MN_imputed_final$EBLL_Count/WI_MN_imputed_final$TESTED*100

#rbind with other state data
OH_MI_CA_data <- filter(States_Combined_EBLLs_tract, State != "WI" & State!= "MN")

All_states_EBLL_imputed_final <-
  rbind(WI_MN_imputed_final, OH_MI_CA_data)

#Save as an rds object
saveRDS(All_states_EBLL_imputed_final, "States_Combined_EBLLs_tract_imputed.rds")

#Save as a csv file
write.csv(All_states_EBLL_imputed_final, "States_Combined_EBLLs_tract_imputed.csv")

#Filter out suppressed values in MN and WI-----------
WI_MN_not_imputed <- filter(WI_MN_imputed, !is.na(EBLL_Count))

#Save as an rds object
saveRDS(WI_MN_not_imputed, "WI_MN_not_imputed.rds")

#Save as a csv file
write.csv(WI_MN_not_imputed, "WI_MN_not_imputed.csv")

