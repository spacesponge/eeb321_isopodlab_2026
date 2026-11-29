
## CREATED BY: Aya Surheyao, LAST UPDATED: 11/28/2026


# import relevant libraries
library(tidyverse)
library(patchwork)
library(tidyr)
library(ggplot2)
library(dplyr)
library(janitor)


# set working directory
setwd("C:/Users/sophi/OneDrive/Documents/EEB-321/eeb321_isopodlab_2026")


# read in isopod data
isopod_df <- clean_names(read_csv("isopod_mass_data.csv")) |>
  select(-`x11`, -`x12`, -`leaf_mass`) |>
  mutate(week = as.integer(week), date = mdy(date))

colnames(isopod_df)
str(isopod_df)



######################### 0: Figures for Methods ###############################

# may not be necessary could potentially also be a table or part of schematic




###################### 1: Trends by Treatment over Time #########################

# incorporate linear regression 


## create combine line plot with all treatments
isopod_df |>
  group_by(treatment, date) |>
  mutate(avg_mass = mean(mass_individual)) |>
  distinct(date, avg_mass, treatment) |>
  ggplot(aes(x = date, y = avg_mass, color = treatment)) +
  geom_line() +
  geom_point() +
  theme_classic() +
  labs(x = "Day of Treatment", y = "Average Individual Mass (g)", 
       title = "Change in Isopod Mass over Time")
  

## create individual plots for each treatment (facet wrap)
isopod_df |>
  group_by(week, treatment) |>
  mutate(avg_mass = mean(mass_individual)) |>
  distinct(treatment, avg_mass, week) |>
  ggplot(aes(x = week, y = avg_mass, color = treatment)) +
  scale_x_continuous(breaks=seq(0,10,by=1)) +
  facet_wrap(~treatment) +
  geom_line() +
  labs(x = "week", y = "Average Body Mass per Individual", 
       title = "Change in P. dilatatus Mass over Time") +
  theme_classic()



################# 2: Total Change in Mass by Treatment #########################


# potentially an ANOVA or hypothesis test for difference in means
# - do we see an increasing trend or some kind of stark jump?
# bootstrapped confidence interval between lowest and highest?


######################### 3: Survivorship Analysis? ############################

# - since we had deaths but definitely the least deaths in the high treatment


# visualize number of individuals over time
isopod_df |>
  group_by(treatment, week) |>
  mutate(avg_ind = mean(n)) |>
  distinct(treatment, week, avg_ind) |>
  ggplot(aes(x = week, y = avg_ind, color = treatment)) +
  facet_wrap(~treatment) +
  geom_step() +
  theme_classic() +
  scale_x_continuous(breaks=seq(0,10,by=1)) +
  labs(x = "Day of Treatment", y = "Mean Individuals Per Replicate", 
       title = "Isopod Survivorship")


## may not be able to attribute differences in survivorship rates to diet alone

