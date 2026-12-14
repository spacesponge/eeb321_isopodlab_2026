
## CREATED BY: Aya Surheyao, LAST UPDATED: 12/11/2026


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
  
  # remove empty columns
  select(-`x11`, -`x12`) |>
  
  # update type casting
  mutate(week = as.integer(week), date = mdy(date), 
         treatment = as.factor(treatment))

# set consistent order of treatment levels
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


isopod_df <- isopod_df |>
  mutate(mass_ind = 1000 * (mass_g / n))
  
  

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


## create individual plots for each treatment (without averaging)
mass_scat_all <- isopod_df |>
  ggplot(aes(x = week, y = mass_ind, color = treatment)) +
  scale_x_continuous(breaks=seq(0,10,by=1)) +
  facet_wrap(~factor(treatment, c("Control", "Low", "Interm.", "High"))) +
  geom_point(alpha = 0.5) +
  geom_smooth(method = "lm") +
  labs(x = "Week of Treatment", y = "Average Body Mass per Individual (mg)", 
       title = "Change in P. dilatatus Mass over Time") +
  theme_classic()

mass_scat_all




## linear regression models

control_lm <- lm(data = isopod_df |>
                   filter(treatment == "Control"), formula = mass_ind ~ week)
low_lm <- lm(data = isopod_df |>
                   filter(treatment == "Low"), formula = mass_ind ~ week)
interm_lm <- lm(data = isopod_df|>
                   filter(treatment == "Interm."), formula = mass_ind ~ week)
high_lm <- lm(data = isopod_df |>
                   filter(treatment == "High"), formula = mass_ind ~ week)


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


######################### 2: Mortality Rates ############################

# - since we had deaths but definitely the least deaths in the high treatment


# visualize number of individuals over time
isopod_df |>
  group_by(treatment, week) |>
  ggplot(aes(x = week, y = n, color = treatment)) +
  scale_x_continuous(breaks=seq(0,10,by=1)) +
  facet_wrap(~factor(treatment, c("Control", "Low", "Interm.", "High"))) +
  geom_point(alpha = 0.5) +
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
  mutate(fpc = 1000 * (fish_mass_g / n))

food_df

food_df |>
  ggplot(aes(x = week, y = fpc, color = treatment)) + 
  scale_x_continuous(breaks=seq(0,10,by=1)) +
  facet_wrap(~treatment) +
  geom_smooth(method = "lm") +
  geom_point(alpha = 0.5) +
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



############ Jixuan's Suggestion: Per Capita Growth vs. Per Capita Food ########


# find the change in growth from one week to the next
# find the per capita food availability associated with the week before observed growth

# # model that assumes mortalities happen almost immediately after food is distributed
# adj_mass_1 <- isopod_df |>
#   select(week, treatment, replicate, mass_g, fish_mass_g, n) |>
#   group_by(treatment, replicate) |>
#   mutate(mass_lag = lag(mass_g / n), food_lag = lag(fish_mass_g), 
#          n_lag = lag(n)) |>
#   mutate(food_pc = 1000 * (food_lag / n), growth = 1000  * ((mass_g/n) - mass_lag))
# 
# 
# 
# adj_mass_1 |>
#   ggplot(aes(x = food_pc, y = growth)) +
#   geom_point(aes(color = treatment)) + 
#   theme_classic() + 
#   labs(x = "Food per Capita", y = "Change in Body Mass per Individual",
#        title = "Normalized Growth by Protein Availability") +
#   geom_smooth(method = "lm", color = "black")


# model that assumes mortalities happen very late
adj_mass_2 <- isopod_df |>
  select(week, treatment, replicate, mass_g, fish_mass_g, n) |>
  group_by(treatment, replicate) |>
  
  # divide food by the n corresponding with the date of feeding, not the n associated with the later week
  mutate(mass_lag = lag(mass_g / n), food_lag = lag(fish_mass_g / n), 
         n_lag = lag(n)) |>
  mutate(food_pc = 1000 * (food_lag), growth = 1000  * ((mass_g/n) - mass_lag))


adj_mass_2 |>
  ggplot(aes(x = food_pc, y = growth)) +
  geom_point(aes(color = treatment)) + 
  theme_classic() + 
  labs(x = "Food per Capita", y = "Change in Body Mass per Individual",
       title = "Normalized Growth by Protein Availability") +
  geom_smooth(method = "lm", color = "black")


fpc_model <- lm(data = adj_mass, formula = growth ~ week)

fin_pred <- predict(fpc_model, newdata = data.frame(week = 9))
init_pred <- predict(fpc_model, newdata = data.frame(week = 1))


fin_pred

fin_pred - init_pred

## model predict that for every additional mg of protein, an individual 
## isopods weekly growth will increase by 0.659 g

# adj_mass |>
#   filter(treatment != "Control") |>
#   ggplot(aes(x = treatment, y = food_pc, fill = treatment)) +
#   geom_boxplot() + 
#   theme_classic() + 
#   labs(x = "Treatment", y = "Food per Capita")

# 
# adj_mass |>
#   filter(treatment != "Control") |>
#   ggplot(aes(x = treatment, y = growth, fill = treatment)) +
#   geom_boxplot() + 
#   theme_classic() + 
#   labs(x = "Treatment", y = "Weekly Body Mass Change per Individual")


# 
# ## look at distribution of body changes per week --> not removing outliers
# adj_mass |>
#   filter(treatment == "High") |>
#   ggplot(aes(x = growth)) +
#   geom_histogram(fill = "seagreen", color = "black", bins = 10)

# question is there a significant difference groups in body mass change per week per individual?
# I could even do another lag, looking at every two weeks?


## assumes weeks can be treated independently
## assumes deaths occur late in the week
  


# # model that assumes mortality happen almost immediately after food is distributed
# adj_mass_3 <- isopod_df |>
#   select(treatment, replicate, mass_g, fish_mass_g, n) |>
#   group_by(treatment, replicate) |>
#   mutate(mass_lag = lag(mass_g / n), food_lag = lag(fish_mass_g), 
#          n_lag = lag(n)) |>
#   mutate(food_pc = 1000 * (food_lag / n), growth = 1000  * ((mass_g/n) - mass_lag))


###################### Permutation Test #######################################

library(infer)


null_distribution <- adj_mass_2 %>% 
  filter(treatment == "High" | treatment == "Control") %>%
  specify(formula = growth ~ treatment) %>% 
  hypothesize(null = "independence") %>% 
  generate(reps = 1000, type = "permute") %>% 
  calculate(stat = "diff in means", order = c("High", "Control"))


obs_diff <- adj_mass_2 %>% 
  filter(treatment == "High" | treatment == "Control") %>%
  specify(formula = growth ~ treatment) %>% 
  calculate(stat = "diff in means", order = c("High", "Control"))

obs_diff

null_distribution |>
  visualize(bins = 10, color = "black") +
  
  # choices for direction are "right", "left", and "both"
  shade_p_value(obs_stat = obs_diff,
                direction = "right") +
  theme_classic()

null_distribution %>% 
  get_p_value(obs_stat = obs_diff, 
              direction = "right")
