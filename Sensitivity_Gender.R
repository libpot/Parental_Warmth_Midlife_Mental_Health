###################################################################
### Parental warmth and mental health and well-being in midlife ###
###################################################################

################################################
############ Sensitivity Analyses ##############
########## Gender-Specific Effects ############
###############################################



library(tidyverse)
library(haven)
library(mice) 
library(marginaleffects)

bcs70_data_imp_raw <- read.csv("C:/Users/hp/Desktop/PhD_Oslo/Research/Parental_warmth/Data/bcs70_data_imp_ext")

# adjustment set
confounders_gend <- "+ gender + migrant_background + children_household + chronic_condition + education + employment_status + social_class + living_situation + parental_smoking + parental_alcoholuse + depression_16 + anxiety_16 + harmful_alcohol_use_16 + smoking_16"

# preparing the dataset
bcs70_data_imp <- bcs70_data_imp_raw %>% 
  mutate(across(c(social_class, hyperactivity, emotional_problems, behavioral_problems, depression_16, anxiety_16, harmful_alcohol_use_16, cong_func_1pca, mother_distress, warmth, anxiety, depression, psychological_wellbeing, life_satisfaction, harmful_alcohol_use, smoking),
                as.numeric),
         across(c(bcsid, gender, migrant_background, chronic_condition, children_household, education, employment_status, living_situation, parental_smoking, parental_alcoholuse, smoking_16, smoking_adol, house_tenure),
                as.factor)) %>% 
  pivot_longer(names_to = "outcome",
               values_to = "score",
               cols = c(anxiety, depression, life_satisfaction, psychological_wellbeing, harmful_alcohol_use, smoking)) %>% 
  select(bcsid, .imp, warmth,  
         gender, migrant_background, children_household, chronic_condition, 
         education, employment_status, social_class, living_situation, house_tenure,
         parental_smoking, parental_alcoholuse, mother_distress, 
         smoking_adol, hyperactivity, behavioral_problems, emotional_problems, cong_func_1pca,
         depression_16, anxiety_16, harmful_alcohol_use_16, smoking_16,
         outcome, score)

longi_models_conti_gend <- bcs70_data_imp %>% 
  group_by(.imp, outcome) %>% 
  nest() %>% 
  filter(outcome != "smoking") %>%
  mutate(adj_model = map(.x = data,
                         ~ glm(as.formula(paste0("score ~ ", "warmth*gender", confounders_gend)), family = "gaussian", data = .x)),
         adj_est = map(.x = adj_model,
                       ~ avg_comparisons(.x, variables = list(warmth = c(0,1)), by = "gender", vcov = "HC3")),
         adj_est_male = map(.x = adj_est,
                            ~ .x[.x$gender == "male",]),
         adj_est_female = map(.x = adj_est,
                            ~ .x[.x$gender == "female",]))
         

longi_models_bin_gend <- bcs70_data_imp %>% 
  group_by(.imp, outcome) %>% 
  nest() %>% 
  filter(outcome == "smoking") %>% 
  mutate(adj_model = map(.x = data,
                         ~ glm(as.formula(paste0("score ~ ", "warmth*gender", confounders_gend)), family = binomial(link = "logit"), data = .x)),
         adj_est = map(.x = adj_model,
                       ~ avg_comparisons(.x, type = "response", variables = list(warmth = c(0,1)), by = "gender", vcov = "HC3")),
         adj_est_male = map(.x = adj_est,
                            ~ .x[.x$gender == "male",]),
         adj_est_female = map(.x = adj_est,
                              ~ .x[.x$gender == "female",]))

effect_est_gend <- select(longi_models_conti_gend, ends_with("male")) %>% 
  bind_rows(., select(longi_models_bin_gend, ends_with("male"))) %>% 
  pivot_longer(cols = adj_est_male:adj_est_female, names_to = "gender", values_to = "contrasts") %>% 
  group_by(gender, outcome) %>%  nest() %>% 
  mutate(contrasts = map(.x = data, ~ summary(pool(.x$contrasts), conf.int = TRUE))) %>% # pooling according to Rubin's rules
  select(contrasts) %>% unnest() %>% 
  select(gender, outcome, estimate, `2.5 %`, `97.5 %`) %>% 
  mutate(across(c(estimate, `2.5 %`, `97.5 %`), 
                ~ ifelse(outcome == "smoking", .x*100, .x)))
write.csv(effect_est_gend, "C:/Users/hp/Desktop/PhD_Oslo/Research/Parental_warmth/Results/Tables/effect_est_gend")

table_effect_est_gend <- effect_est_gend %>% 
  mutate(across(c(estimate, `2.5 %`, `97.5 %`), 
                ~ ifelse(outcome %in% c("life_satisfaction", "psychological_wellbeing"), -.x, .x)),
         across(c(estimate, `2.5 %`, `97.5 %`), 
                ~ formatC(round(.x, 2), format = "f", digits = 2)),
         estimate = paste0(estimate, " (", `2.5 %`, ", ", `97.5 %`, ")")) %>% 
  select(gender, outcome, estimate) %>% 
  pivot_wider(names_from = "gender",
              values_from = "estimate")
write.csv(table_effect_est_gend, "C:/Users/hp/Desktop/PhD_Oslo/Research/Parental_warmth/Results/Tables/table_effect_est_gend")


