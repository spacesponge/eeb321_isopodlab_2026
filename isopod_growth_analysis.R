
## CREATED BY: Aya Surheyao, LAST UPDATED: 11/30/2026


# import relevant libraries
library(tidyverse)
library(patchwork)
library(tidyr)
library(ggplot2)
library(dplyr)
library(janitor)
library(gt)


# set working directory
setwd("C:/Users/sophi/OneDrive/Documents/EEB-321/eeb321_isopodlab_2026")


# read in isopod data
isopod_df <- clean_names(read_csv("isopod_mass_data.csv")) |>
  select(-`x11`, -`x12`, -`leaf_mass`) |>
  mutate(week = as.integer(week), date = mdy(date), 
         treatment = as.factor(treatment))


isopod_df$treatment <- factor(isopod_df$treatment, 
                              levels = c("Control", "Low","Interm.", "High"))

colnames(isopod_df)
str(isopod_df)



######################### 0: Figures for Methods ###############################

# may not be necessary could potentially also be a table or part of schematic




###################### 1: Trends by Treatment over Time #########################

# incorporate linear regression 

# create data frame for mean mass per individual
mass_df <- isopod_df |>
  group_by(treatment, week) |>
  mutate(avg_mass = (1000 *mean(mass_individual))) |>
  distinct(week, avg_mass, treatment) |>
  ungroup()

## create combine line plot with all treatments
mass_df |>
  ggplot(aes(x = week, y = avg_mass, color = treatment)) +
  scale_x_continuous(breaks=seq(0,10,by=1)) +
  geom_line() +
  geom_point() +
  theme_classic() +
  labs(x = "Day of Treatment", y = "Average Individual Mass (g)", 
       title = "Change in Isopod Mass over Time")
  

## create individual plots for each treatment (facet wrap)
mass_scatter <- mass_df |>
  ggplot(aes(x = week, y = avg_mass, color = treatment)) +
  scale_x_continuous(breaks=seq(0,10,by=1)) +
  facet_wrap(~factor(treatment, c("Control", "Low", "Interm.", "High"))) +
  geom_point() +
  geom_smooth(method = "lm") +
  labs(x = "Week of Treatment", y = "Average Body Mass per Individual (mg)", 
       title = "Change in P. dilatatus Mass over Time") +
  theme_classic()

mass_scatter

## linear regression models

control_lm <- lm(data = mass_df |>
                   filter(treatment == "Control"), formula = avg_mass ~ week)
low_lm <- lm(data = mass_df |>
                   filter(treatment == "Low"), formula = avg_mass ~ week)
interm_lm <- lm(data = mass_df |>
                   filter(treatment == "Interm."), formula = avg_mass ~ week)
high_lm <- lm(data = mass_df |>
                   filter(treatment == "High"), formula = avg_mass ~ week)


# summary(control_lm)$r.squared
# summary(low_lm)$r.squared
# summary(interm_lm)$r.squared
# summary(high_lm)$r.squared


summary(control_lm)
summary(low_lm)
summary(interm_lm)
summary(high_lm)


# model prediction after 9 weeks
c_pred <- predict(control_lm, newdata = data.frame(week = 9))
l_pred <- predict(low_lm, newdata = data.frame(week = 9))
i_pred <- predict(interm_lm, newdata = data.frame(week = 9))
h_pred <- predict(high_lm, newdata = data.frame(week = 9))

# model prediction of 1 week (beginning of experiment)
c_low <- predict(control_lm, newdata = data.frame(week = 1))
l_low <- predict(low_lm, newdata = data.frame(week = 1))
i_low <- predict(interm_lm, newdata = data.frame(week = 1))
h_low <- predict(high_lm, newdata = data.frame(week = 1))

# model-prediction change in body mass per individual
c_pred - c_low
l_pred - l_low
i_pred - i_low
h_pred - h_low



################# 2: Total Change in Mass by Treatment #########################


# potentially an ANOVA or hypothesis test for difference in means
# - do we see an increasing trend or some kind of stark jump?
# bootstrapped confidence interval between lowest and highest?


mass_bar <- mass_df |>
  filter(week == "1" | week == "9") |>
  pivot_wider(names_from = week, values_from = avg_mass) |>
  mutate(diff_mass = `9`- `1`) |>
  ggplot(aes(x = treatment, y = diff_mass, fill = treatment)) +
  geom_bar(stat = "identity", color = "black") +
  labs(x = "Treatment", y  = "Mean Change in Mass per Individual (g)") +
  theme_classic()



mass_bar_adj <- mass_df |>
  filter(week == "1" | week == "9") |>
  mutate(mass_adj = case_when(
    treatment == "Control" ~ avg_mass,
    treatment == "Low" ~ avg_mass / 0.00180,
    treatment == "Interm." ~ avg_mass / 0.00380,
    treatment == "High" ~ avg_mass / 0.00632)) |>
  pivot_wider(names_from = week, values_from = avg_mass) |>
  mutate(diff_mass = `9`- `1`) |>
  ggplot(aes(x = treatment, y = diff_mass, fill = treatment)) +
  geom_bar(stat = "identity", color = "black") +
  labs(x = "Treatment", y  = "Mean Change in Mass per Individual (g)") +
  theme_classic()

mass_bar

mass_scatter / mass_bar



######################### 3: Survivorship Analysis? ############################

# - since we had deaths but definitely the least deaths in the high treatment


# visualize number of individuals over time
isopod_df |>
  group_by(treatment, week) |>
  mutate(avg_ind = mean(n)) |>
  distinct(treatment, week, avg_ind) |>
  ggplot(aes(x = week, y = avg_ind, color = treatment)) +
  scale_x_continuous(breaks=seq(0,10,by=1)) +
  facet_wrap(~factor(treatment, c("Control", "Low", "Interm.", "High"))) +
  geom_point() +
  geom_smooth(method = "lm") +
  theme_classic() +
  scale_x_continuous(breaks=seq(0,10,by=1)) +
  labs(x = "Day of Treatment", y = "Mean Individuals Per Replicate", 
       title = "Isopod Mortality Rates")




# step chart: visualize number of individuals over time
isopod_df |>
  group_by(treatment, week) |>
  mutate(avg_ind = mean(n)) |>
  distinct(treatment, week, avg_ind) |>
  ggplot(aes(x = week, y = avg_ind, color = treatment)) +
  scale_x_continuous(breaks=seq(0,10,by=1)) +
  facet_wrap(~factor(treatment, c("Control", "Low", "Interm.", "High"))) +
  geom_step(linewidth = 0.8) +
  theme_bw() +
  scale_x_continuous(breaks=seq(0,10,by=1)) +
  labs(x = "Week of Treatment", y = "Mean Individuals Per Replicate", 
       title = "Change in Replicate Sample Size")



###############################################################################


isopod_df |>
  group_by(week, treatment, replicate) |>
  mutate(food_capita = fish_mass_g / n) |>
  ungroup() |>
  select(treatment, food_capita) |>
  group_by(treatment) |>
  mutate(mean_food = mean(food_capita, na.rm = TRUE)) |>
  distinct(treatment, mean_food)



## show the true food availability per capita

food_df <- isopod_df |>
  mutate(fpc = 1000 * (fish_mass_g / n)) |>
  group_by(treatment, week) |>
  mutate(mean_fpc = mean(fpc)) |>
  select(week, treatment, fpc, mean_fpc)

food_df

food_df |>
  ggplot(aes(x = week, y = mean_fpc, color = treatment)) + 
  scale_x_continuous(breaks=seq(0,10,by=1)) +
  facet_wrap(~treatment) +
  geom_point() +
  geom_smooth(method = "lm") +
  labs(x = "Week of Treatment", y = "Mean Minnow Mass per Individual (mg)",
       title = "Change in Per Capita Protein Across Treatments") +
  theme_classic()

# 
# food_df |>
#   ggplot(aes(x = week, y = mean_fpc, color = treatment)) + 
#   facet_wrap(~treatment) +
#   geom_step() +
#   labs(x = "Week of Treatment", y = "Mean Minnow Mass per Capita") +
#   theme_classic()


fpc_low <- lm(data = food_df |>
                filter(treatment == "Low"), formula = fpc ~ week)
fpc_interm <- lm(data = food_df |>
                   filter(treatment == "Interm."), formula = fpc ~ week)
fpc_high <- lm(data = food_df |>
                 filter(treatment == "High"), formula = fpc ~ week)


summary(fpc_low)
summary(fpc_interm)
summary(fpc_high)


predict(fpc_interm, newdata = data.frame(week = 9)) - predict(fpc_interm, newdata = data.frame(week = 1))

## may not be able to attribute differences in survivorship rates to diet alone


isopod_df |>
  filter(week == "1", treatment == "Interm.") |>
  summarize(sum(n))

isopod_df |>
  filter(week == "9", treatment == "Interm.") |>
  summarize(sum(n))



