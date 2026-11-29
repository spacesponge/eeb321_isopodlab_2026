
## CREATED BY: Aya Surheyao, LAST UPDATED: 11/28/2026


# import relevant libraries
library(tidyverse)
library(patchwork)
library(tidyr)
library(ggplot2)


# set working directory
setwd("C:/Users/sophi/OneDrive/Documents/EEB-321/eeb321_isopodlab_2026")


# read in isopod data
isopod_df <- read_csv("isopod_mass_data.csv") |>
  select(-`...11`, -`...12`)

colnames(isopod_df)

str(isopod_df)



######################### 0: Figures for Methods ###############################

# may not be necessary could potentially also be a table or part of schematic




###################### 1: Trends by Treatment over Time #########################

# incorporate linear regression 





################# 2: Total Change in Mass by Treatment #########################


# potentially an ANOVA or hypothesis test for difference in means
# - do we see an increasing trend or some kind of stark jump?
# bootstrapped confidence interval between lowest and highest?


######################### 3: Survivorship Analysis? ############################

# - since we had deaths but definitely the least deaths in the high treatment
