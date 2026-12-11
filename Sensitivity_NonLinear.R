###################################################################
### Parental warmth and mental health and well-being in midlife ###
###################################################################

################################################
############ Sensitivity Analyses ##############
############ Non-Linear Modelling #############
###############################################


library(tidyverse)
library(haven)
library(mice) 
library(marginaleffects)
library(splines)

bcs70_data_imp_raw <- read.csv("C:/Users/hp/Desktop/PhD_Oslo/Research/Parental_warmth/Data/bcs70_data_imp")

# adjustment set
confounders <- "+ gender + migrant_background + children_household + chronic_condition + education + employment_status + social_class + living_situation + parental_smoking + parental_alcoholuse + smoking_adol + hyperactivity + behavioral_problems + emotional_problems + mother_distress"

# preparing the dataset
bcs70_data_imp <- bcs70_data_imp_raw %>% 
  mutate(across(c(social_class, hyperactivity, emotional_problems, behavioral_problems, mother_distress, warmth, anxiety, depression, psychological_wellbeing, life_satisfaction, harmful_alcohol_use, smoking),
                as.numeric),
         across(c(bcsid, gender, migrant_background, chronic_condition, children_household, education, employment_status, living_situation, parental_smoking, parental_alcoholuse, smoking_adol),
                as.factor)) %>% 
  pivot_longer(names_to = "outcome",
               values_to = "score",
               cols = c(anxiety, depression, life_satisfaction, psychological_wellbeing, harmful_alcohol_use, smoking)) %>% 
  select(bcsid, .imp, warmth,  
         gender, migrant_background, children_household, chronic_condition, 
         education, employment_status, social_class, living_situation, 
         parental_smoking, parental_alcoholuse, mother_distress,
         smoking_adol, hyperactivity, behavioral_problems, emotional_problems,
         outcome, score)

longi_models_conti_nonlin <- bcs70_data_imp %>% 
  group_by(.imp, outcome) %>% 
  nest() %>% 
  filter(outcome != "smoking") %>% 
  mutate(adj_model = map(.x = data,
                         ~ glm(as.formula(paste0("score ~ ", "ns(warmth, df = 2)", confounders)), family = "gaussian", data = .x)),
         adj_est_p10 = map(.x = adj_model,
                           ~ avg_comparisons(.x, variables = list(warmth = c(0,1)), vcov = "HC3")),
         adj_est_p05 = map(.x = adj_model,
                           ~ avg_comparisons(.x, variables = list(warmth = c(0,0.5)), vcov = "HC3")),
         adj_est_m05 = map(.x = adj_model,
                           ~ avg_comparisons(.x, variables = list(warmth = c(0,-0.5)), vcov = "HC3")),
         adj_est_m10 = map(.x = adj_model,
                           ~ avg_comparisons(.x, variables = list(warmth = c(0,-1.0)), vcov = "HC3")),
         adj_est_m15 = map(.x = adj_model,
                           ~ avg_comparisons(.x, variables = list(warmth = c(0,-1.5)), vcov = "HC3")),
         adj_est_m20 = map(.x = adj_model,
                           ~ avg_comparisons(.x, variables = list(warmth = c(0,-2)), vcov = "HC3")))

longi_models_bin_nonlin <- bcs70_data_imp %>% 
  group_by(.imp, outcome) %>% 
  nest() %>% 
  filter(outcome == "smoking") %>% 
  mutate(adj_model = map(.x = data,
                         ~ glm(as.formula(paste0("score ~ ", "ns(warmth, df = 2)", confounders)), family = binomial(link = "logit"), data = .x)),
         adj_est_p10 = map(.x = adj_model,
                           ~ avg_comparisons(.x, variables = list(warmth = c(0,1)), type = "response", vcov = "HC3")),
         adj_est_p05 = map(.x = adj_model,
                           ~ avg_comparisons(.x, variables = list(warmth = c(0,0.5)), type = "response", vcov = "HC3")),
         adj_est_m05 = map(.x = adj_model,
                           ~ avg_comparisons(.x, variables = list(warmth = c(0,-0.5)), type = "response", vcov = "HC3")),
         adj_est_m10 = map(.x = adj_model,
                           ~ avg_comparisons(.x, variables = list(warmth = c(0,-1.0)), type = "response", vcov = "HC3")),
         adj_est_m15 = map(.x = adj_model,
                           ~ avg_comparisons(.x, variables = list(warmth = c(0,-1.5)), type = "response", vcov = "HC3")),
         adj_est_m20 = map(.x = adj_model,
                           ~ avg_comparisons(.x, variables = list(warmth = c(0,-2)), type = "response", vcov = "HC3")))

effect_est_nonlin <- select(longi_models_conti_nonlin, starts_with("adj_est")) %>% 
  bind_rows(., select(longi_models_bin_nonlin, starts_with("adj_est"))) %>% 
  group_by(outcome) %>%  nest() %>% 
  mutate(contrasts = map(.x = data, ~ summary(pool(.x$adj_est), conf.int = TRUE))) %>% 
  select(contrasts) %>% unnest() %>% 
  select(outcome,  estimate, `2.5 %`, `97.5 %`) %>% 
  mutate(across(c(estimate, `2.5 %`, `97.5 %`), 
                ~ ifelse(outcome == "smoking", .x*100, .x)))
write.csv(effect_est_nonlin, "C:/Users/hp/Desktop/PhD_Oslo/Research/Parental_warmth/Results/Tables/effect_est_nonlin")


