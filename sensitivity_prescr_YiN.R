########################################################
### SENSITIVITY ANALYSIS: PSYCHOTROPIC PRESCRIPTIONS ###
########################################################

#################################################################
### PARENTAL WARMTH AND MENTAL HEALTH & WELLBEING IN MIDLIFE ###
################################################################

### MAIN ANALYSES ###

# loading packages
library(devtools)
library(haven) # data loading
library(tidyverse) # data pre-processing
library(mice) # multiple imputation
library(marginaleffects) # average effects
library(CMAverse)

UiN_data_weights <- read.csv("N:/durable/Data_analyses/Libor/Social_Gradient_Mental_Health_Lifespan/data/UiN_data_IPAW")
warmth_linked_data_imp_raw <- read.csv("N:/durable/Data_analyses/Libor/Parental_Warmth/Data/warmth_linked_data_imp") %>% 
  merge(., UiN_data_weights, by = "id")
warmth_linked_data_raw <- read.csv("N:/durable/Data_analyses/Libor/Parental_Warmth/Data/YiN_warmth_linked_data") %>% 
  merge(., UiN_data_weights, by = "id")


# adjustment set
confounders <- " + baseline_age + gender + ethnicity + siblings + chronic_condition + parental_education + parental_employment + parental_occupation + living_situation + parental_smoking + parental_alcoholuse + anxiety_1 + depression_1 + selfesteem_1 + loneliness_1 + smoking_1 + harmful_alcoholuse_1"

# preparing the dataset
warmth_linked_data_prescr <- warmth_linked_data_imp_raw %>% 
  mutate(across(c(baseline_age, warmth_care, parental_occupation, starts_with(c("depression", "anxiety", "loneliness", "selfesteem", "harmful_alcoholuse", "soc_connections", "smoking")), antidepressants, anxiolytics),
                as.numeric),
         across(c(gender, ethnicity, siblings, chronic_condition, parental_education, parental_employment, living_situation, parental_alcoholuse, parental_smoking, living_sit_t3, employment_t3, education_t3),
                as.factor)) %>% 
  pivot_longer(names_to = "outcome",
               values_to = "score",
               cols = c(antidepressants, anxiolytics)) %>% 
  select(id, .imp, weights, 
         warmth_care,  
         baseline_age, gender, ethnicity, siblings, chronic_condition, 
         parental_education, parental_employment, parental_occupation, living_situation,
         starts_with("soc_connections"), living_sit_t3, employment_t3, education_t3,
         parental_smoking, parental_alcoholuse, 
         anxiety_1, depression_1, loneliness_1, selfesteem_1, harmful_alcoholuse_1, smoking_1,
         outcome, score)

longi_models_prescr <- warmth_linked_data_prescr %>% 
  group_by(.imp, outcome) %>% 
  nest() %>% 
  filter(outcome %in% c("antidepressants", "anxiolytics")) %>% 
  mutate(unadj_model = map(.x = data,
                           ~ glm(score ~ warmth_care, family = binomial(link = "logit"), data = .x, weights = .x$weights)),
         unadj_est = map2(.x = unadj_model,
                          .y = data,
                          ~ avg_comparisons(.x, variables = list(warmth_care = c(0,1)), type = "response", vcov = "HC3", wts = .y$weights)),
         adj_model = map(.x = data,
                         ~ glm(as.formula(paste0("score ~ ", "warmth_care", confounders)), binomial(link = "logit"), data = .x, weights = .x$weights)),
         adj_est = map2(.x = adj_model,
                        .y = data,
                        ~ avg_comparisons(.x, variables = list(warmth_care = c(0,1)), type = "response", vcov = "HC3", wts = .y$weights)))


effect_est_prescr <- select(longi_models_prescr, ends_with("_est")) %>% 
  pivot_longer(cols = c(unadj_est, adj_est), names_to = "effect", values_to = "contrasts") %>% 
  group_by(effect, outcome) %>%  nest() %>% 
  mutate(contrasts = map(.x = data, ~ summary(pool(.x$contrasts), conf.int = TRUE))) %>% # pooling according to Rubin's rules
  select(contrasts) %>% unnest() %>% 
  select(effect, outcome, contrast, estimate, `2.5 %`, `97.5 %`) %>% 
  mutate(effect = ifelse(effect == "unadj_est", "unadjusted", "adjusted"),
         across(c(estimate, `2.5 %`, `97.5 %`), 
                ~ .x * 100)) 

table_effect_est_prescr <- effect_est_prescr %>% 
  mutate(across(c(estimate, `2.5 %`, `97.5 %`), 
                ~ formatC(round(.x, 2), format = "f", digits = 2)),
         estimate = paste0(estimate, " (", `2.5 %`, ", ", `97.5 %`, ")")) %>% 
  select(effect, outcome, estimate) %>% 
  pivot_wider(names_from = "effect",
              values_from = "estimate")
write.csv(table_effect_est_prescr, "N:/durable/Data_analyses/Libor/Parental_Warmth/Results/Tables/table_effect_est_prescr")
