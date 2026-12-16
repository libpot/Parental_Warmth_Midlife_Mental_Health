###############################################
### SENSITIVITY ANALYSIS: EPOSURE CONTRAST ###
##############################################


#################################################################
### PARENTAL WARMTH AND MENTAL HEALTH & WELLBEING IN MIDLIFE ###
################################################################

### MAIN ANALYSES ###

# loading packages
library(haven) # data loading
library(tidyverse) # data pre-processing
library(mice) # multiple imputation
library(marginaleffects) # average effects


UiN_data_weights <- read.csv("N:/durable/Data_analyses/Libor/Social_Gradient_Mental_Health_Lifespan/data/UiN_data_IPAW")
warmth_linked_data_imp_raw <- read.csv("N:/durable/Data_analyses/Libor/Parental_Warmth/Data/warmth_linked_data_imp") %>% 
  merge(., UiN_data_weights, by = "id")
warmth_linked_data_raw <- read.csv("N:/durable/Data_analyses/Libor/Parental_Warmth/Data/YiN_warmth_linked_data") %>% 
  merge(., UiN_data_weights, by = "id")


# adjustment set
confounders <- " + baseline_age + gender + ethnicity + siblings + chronic_condition + parental_education + parental_employment + parental_occupation + living_situation + parental_smoking + parental_alcoholuse + anxiety_1 + depression_1 + selfesteem_1 + loneliness_1 + smoking_1 + harmful_alcoholuse_1"

# preparing the dataset
warmth_linked_data_imp <- warmth_linked_data_imp_raw %>% 
  mutate(across(c(baseline_age, warmth_care, parental_occupation, starts_with(c("depression", "anxiety", "loneliness", "selfesteem", "harmful_alcoholuse", "soc_connections", "smoking"))),
                as.numeric),
         across(c(gender, ethnicity, siblings, chronic_condition, parental_education, parental_employment, living_situation, parental_alcoholuse, parental_smoking, living_sit_t3, employment_t3, education_t3),
                as.factor)) %>% 
  pivot_longer(names_to = "outcome",
               values_to = "score",
               cols = c(anxiety_5, depression_5, loneliness_5, selfesteem_5, harmful_alcoholuse_5, smoking_5)) %>% 
  select(id, .imp, weights, 
         warmth_care,  
         baseline_age, gender, ethnicity, siblings, chronic_condition, 
         parental_education, parental_employment, parental_occupation, living_situation,
         starts_with("soc_connections"), living_sit_t3, employment_t3, education_t3,
         parental_smoking, parental_alcoholuse, 
         anxiety_1, depression_1, loneliness_1, selfesteem_1, harmful_alcoholuse_1, smoking_1,
         outcome, score)


longi_models_conti_exp_contr <- warmth_linked_data_imp %>% 
  group_by(.imp, outcome) %>% 
  nest() %>% 
  filter(!(outcome == "smoking_5")) %>% 
  mutate(adj_model = map(.x = data,
                         ~ glm(as.formula(paste0("score ~ ", "warmth_care", confounders)), family = "gaussian", data = .x, weights = .x$weights)),
         adj_est = map2(.x = adj_model,
                        .y = data,
                        ~ avg_comparisons(.x, variables = list(warmth_care = c(-0.32,1.55)), vcov = "HC3", wts = .y$weights))) 

longi_models_bin_exp_contr <- warmth_linked_data_imp %>% 
  group_by(.imp, outcome) %>% 
  nest() %>% 
  filter(outcome == "smoking_5") %>% 
  mutate(adj_model = map(.x = data,
                         ~ glm(as.formula(paste0("score ~ ", "warmth_care", confounders)), binomial(link = "logit"), data = .x, weights = .x$weights)),
         adj_est = map2(.x = adj_model,
                        .y = data,
                        ~ avg_comparisons(.x, variables = list(warmth_care = c(-0.32,1.55)), type = "response", vcov = "HC3", wts = .y$weights)))


effect_est_exp_contr <- select(longi_models_conti_exp_contr, ends_with("_est")) %>% 
  bind_rows(., select(longi_models_bin_exp_contr, ends_with("_est"))) %>% 
  group_by(outcome) %>%  nest() %>% 
  mutate(contrasts = map(.x = data, ~ summary(pool(.x$adj_est), conf.int = TRUE))) %>% # pooling according to Rubin's rules
  select(contrasts) %>% unnest() %>% 
  select(outcome, estimate, `2.5 %`, `97.5 %`) %>% 
  mutate(across(c(estimate, `2.5 %`, `97.5 %`), 
                ~ ifelse(outcome == "smoking_5", .x * 100, .x))) 
write.csv(effect_est_exp_contr, "N:/durable/Data_analyses/Libor/Parental_Warmth/Results/Tables/effect_est_exp_contr")

table_effect_est_exp_contr <- effect_est_exp_contr %>% 
  mutate(across(c(estimate, `2.5 %`, `97.5 %`), 
                ~ formatC(round(.x, 2), format = "f", digits = 2)),
         estimate = paste0(estimate, " (", `2.5 %`, ", ", `97.5 %`, ")")) %>% 
  select(outcome, estimate)
write.csv(table_effect_est_exp_contr, "N:/durable/Data_analyses/Libor/Parental_Warmth/Results/Tables/table_effect_est_exp_contr")
