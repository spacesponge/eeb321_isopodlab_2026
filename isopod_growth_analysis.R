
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


summary(control_lm)$r.squared
summary(low_lm)$r.squared
summary(interm_lm)$r.squared
summary(high_lm)$r.squared


summary(control_lm)
summary(low_lm)
summary(interm_lm)
summary(high_lm)

c_pred <- predict(control_lm, newdata = data.frame(week = 9))
l_pred <- predict(low_lm, newdata = data.frame(week = 9))
i_pred <- predict(interm_lm, newdata = data.frame(week = 9))
h_pred <- predict(high_lm, newdata = data.frame(week = 9))


c_low <- predict(control_lm, newdata = data.frame(week = 1))
l_low <- predict(low_lm, newdata = data.frame(week = 1))
i_low <- predict(interm_lm, newdata = data.frame(week = 1))
h_low <- predict(high_lm, newdata = data.frame(week = 1))


c_pred - c_low
l_pred - l_low
i_pred - i_low
h_pred - h_low

c_low

mass_df |>
  filter(week == 1) |>
  distinct(avg_mass, treatment) |>
  mutate(mod_pred = case_when(
    treatment == "Control" ~ c_pred,
    treatment == "Low" ~ l_pred,
    treatment == "Interm." ~ i_pred,
    treatment == "High" ~ h_pred
  )) |>
  mutate(diff = 1000 * (mod_pred - avg_mass)) |>
  select(avg_mass, treatment, diff) |>
  gt()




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

mass_bar_

mass_scatter / mass_bar
  

# mass_df |>
#   filter(week == "1" | week == "9") |>
#   ggplot(aes(x = week, y= avg_mass, color = treatment)) +
#   facet_wrap(~treatment) +
#   geom_point()

mass_df



######################### 3: Survivorship Analysis? ############################

# - since we had deaths but definitely the least deaths in the high treatment


# visualize number of individuals over time
isopod_df |>
  group_by(treatment, week) |>
  mutate(avg_ind = mean(n)) |>
  distinct(treatment, week, avg_ind) |>
  ggplot(aes(x = week, y = avg_ind, color = treatment)) +
  facet_wrap(~factor(treatment, c("Control", "Low", "Interm.", "High"))) +
  geom_point() +
  geom_smooth(method = "lm") +
  theme_classic() +
  scale_x_continuous(breaks=seq(0,10,by=1)) +
  labs(x = "Day of Treatment", y = "Mean Individuals Per Replicate", 
       title = "Isopod Mortality Rates")







# visualize number of individuals over time
isopod_df |>
  group_by(treatment, week) |>
  mutate(avg_ind = mean(n)) |>
  distinct(treatment, week, avg_ind) |>
  ggplot(aes(x = week, y = avg_ind, color = treatment)) +
  facet_wrap(~factor(treatment, c("Control", "Low", "Interm.", "High"))) +
  geom_step() +
  theme_classic() +
  scale_x_continuous(breaks=seq(0,10,by=1)) +
  labs(x = "Day of Treatment", y = "Mean Individuals Per Replicate", 
       title = "Isopod Mortality Rates")




 
isopod_df |>
  group_by(treatment) |>
  mutate(avg_n = mean(n)) |>
  distinct(treatment, avg_n)



n_df <- isopod_df |>
  group_by(treatment) |>
  mutate(avg_n = mean(n)) |>
  distinct(treatment, avg_n)



isopod_df |>
  ggplot(aes(x = treatment, fill = treatment)) +
  geom_bar(data = n_df, aes(y = avg_n), stat = "identity", alpha = 0.3,
           color = "black") +
  # geom_point(data = n_df, aes(y = avg_n)) +
  geom_jitter(aes(y = n, color = treatment)) +
  labs(x = "Treatment", y = "Mean Individuals Per Replicate") +
  theme_classic()




isopod_df |>
  ggplot(aes(x = treatment, y = n, fill = treatment)) +
  geom_boxplot(alpha = 0.2) +
  # geom_point(data = n_df, aes(y = avg_n)) +
  geom_jitter(aes(y = n, color = treatment), height = 0) +
  labs(x = "Treatment", y = "Mean Individuals Per Replicate") +
  theme_classic()



library(infer)


# First, generate the null distribution
set.seed(201)
null_distribution <- isopod_df |>
  specify(n ~ treatment) |>
  hypothesize(null = "independence") |>
  generate(reps = 1000, type = "permute") |>
  calculate(stat = "F")


# Second, compute the observed F statistic
obs_f_stat <- isopod_df |>
  specify(n ~ treatment) |>
  calculate(stat = "F")

obs_f_stat

# Third, visualize the F distribution and p-value
null_distribution |>
  visualize(method = "both") + 
  shade_p_value(obs_f_stat,
                direction = "greater")


# Fourth, compute the p-value directly 
# always use "greater" with ANOVA and its F distribution
null_distribution |>
  get_p_value(obs_f_stat,
              direction = "greater")

#F distribution explained later in lecture
#specify(reponse = CrimeCount, explanatory = CouncilDistrict_cat)






null_distribution <- isopod_df %>% 
  filter(treatment == "Control" | treatment == "High") %>%
  specify(formula = mass_individual ~ treatment) %>% 
  hypothesize(null = "independence") %>% 
  generate(reps = 1000, type = "permute") %>% 
  calculate(stat = "diff in means", order = c("High", "Control"))

null_distribution |>
  visualize(bins = 10)


# observed difference in proportions
obs_diff_hc <- isopod_df %>% 
  specify(mass_individual ~ treatment) %>% 
  calculate(stat = "diff in means", order = c("High", "Control"))



#print(obs_diff_prop) #0.292

###############################################################################








isopod_df |>
  group_by(week, treatment, replicate) |>
  mutate(food_capita = fish_mass_g / n) |>
  ungroup() |>
  select(treatment, food_capita) |>
  group_by(treatment) |>
  mutate(mean_food = mean(food_capita, na.rm = TRUE)) |>
  distinct(treatment, mean_food)






# Load required packages
library(survival)
library(survminer)

# Fit survival data using the Kaplan-Meier method
surv_object <- Surv(time = isopod_df$week, event = )
surv_object 






# isopod_df |>
#   group_by(treatment, week) |>
#   mutate(mean_food = mean(fish_mass_g), mean_mass = mean(mass_individual)) |>
#   distinct(mean_food, mean_mass, week, treatment, n) |>
#   group_by(treatment)|>
#   mutate(lag_mass = lag(mean_mass), food_adj = mean_food / 
#          food_adj = if_else(!is.na(lag_mass), mean_food / lag_mass, mean_food /)) 



## may not be able to attribute differences in survivorship rates to diet alone

