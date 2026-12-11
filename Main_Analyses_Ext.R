###################################################################
### Parental warmth and mental health and well-being in midlife ###
###################################################################

#########################################
############ Main Analyses ##############
####### Birth Cohort Study 1970 #########
#########################################



library(tidyverse)
library(haven)
library(mice) 
library(marginaleffects)

bcs70_data_imp_ext_raw <- read.csv("C:/Users/hp/Desktop/PhD_Oslo/Research/Parental_warmth/Data/bcs70_data_imp_ext")

# adjustment set
confounders <- "+ gender + migrant_background + children_household + chronic_condition + education + employment_status + social_class + living_situation + parental_smoking + parental_alcoholuse + depression_16 + anxiety_16 + harmful_alcohol_use_16 + smoking_16"
confounders_ext <- "+ gender + migrant_background + children_household + chronic_condition + education + employment_status + social_class + living_situation + parental_smoking + parental_alcoholuse + depression_16 + anxiety_16 + harmful_alcohol_use_16 + smoking_16 + house_tenure + cong_func_1pca + mother_distress"

# preparing the dataset
bcs70_data_imp_ext <- bcs70_data_imp_ext_raw %>% 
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

# Longitudinal Modelling
longi_models_conti <- bcs70_data_imp_ext %>% 
  group_by(.imp, outcome) %>% 
  nest() %>% 
  filter(outcome != "smoking") %>% 
  mutate(unadj_model = map(.x = data,
                           ~ glm(score ~ warmth, family = "gaussian", data = .x)),
         adj_model = map(.x = data,
                         ~ glm(as.formula(paste0("score ~ ", "warmth", confounders)), family = "gaussian", data = .x)),
         adj_model_ext = map(.x = data,
                             ~ glm(as.formula(paste0("score ~ ", "warmth", confounders_ext)), family = "gaussian", data = .x)),
         unadj_est = map(.x = unadj_model,
                         ~ avg_comparisons(.x, variables = list(warmth = c(0,1)), vcov = "HC3")),
         adj_est = map(.x = adj_model,
                       ~ avg_comparisons(.x, variables = list(warmth = c(0,1)), vcov = "HC3")),
         adj_est_ext = map(.x = adj_model_ext,
                       ~ avg_comparisons(.x, variables = list(warmth = c(0,1)), vcov = "HC3")))
         

longi_models_bin <- bcs70_data_imp_ext %>% 
  group_by(.imp, outcome) %>% 
  nest() %>% 
  filter(outcome == "smoking") %>% 
  mutate(unadj_model = map(.x = data,
                           ~ glm(score ~ warmth, family = binomial(link = "logit"), data = .x)),
         adj_model = map(.x = data,
                         ~ glm(as.formula(paste0("score ~ ", "warmth", confounders)), family = binomial(link = "logit"), data = .x)),
         adj_model_ext = map(.x = data,
                             ~ glm(as.formula(paste0("score ~ ", "warmth", confounders_ext)), family = binomial(link = "logit"), data = .x)),
         unadj_est = map(.x = unadj_model,
                         ~ avg_comparisons(.x, type = "response", variables = list(warmth = c(0,1)), vcov = "HC3")),
         adj_est = map(.x = adj_model,
                       ~ avg_comparisons(.x, type = "response", variables = list(warmth = c(0,1)), vcov = "HC3")),
         adj_est_ext = map(.x = adj_model_ext,
                       ~ avg_comparisons(.x, type = "response", variables = list(warmth = c(0,1)), vcov = "HC3")))

effect_est_mh16 <- select(longi_models_conti, contains("_est")) %>% 
  bind_rows(., select(longi_models_bin, contains("_est"))) %>% 
  pivot_longer(cols = unadj_est:adj_est_ext, names_to = "effect", values_to = "contrasts") %>% 
  group_by(effect, outcome) %>%  nest() %>% 
  mutate(contrasts = map(.x = data, ~ summary(pool(.x$contrasts), conf.int = TRUE))) %>% # pooling according to Rubin's rules
  select(contrasts) %>% unnest() %>% 
  select(effect, outcome, estimate, `2.5 %`, `97.5 %`) %>% 
  mutate(across(c(estimate, `2.5 %`, `97.5 %`), 
                ~ ifelse(outcome == "smoking", .x*100, .x)))
write.csv(effect_est_mh16, "C:/Users/hp/Desktop/PhD_Oslo/Research/Parental_warmth/Results/Tables/effect_est_mh16")


table_effect_est_mh16 <- effect_est_mh16 %>% 
  mutate(across(c(estimate, `2.5 %`, `97.5 %`), 
                ~ formatC(round(.x, 2), format = "f", digits = 2)),
         estimate = paste0(estimate, " (", `2.5 %`, ", ", `97.5 %`, ")")) %>% 
  select(outcome, estimate)
write.csv(table_effect_est_mh16, "C:/Users/hp/Desktop/PhD_Oslo/Research/Parental_warmth/Results/Tables/table_effect_est_mh16")

