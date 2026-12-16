#####################################################
### SENSITIVITY ANALYSIS: GENDER-SPECIFIC EFFECTS ###
#####################################################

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
library(patchwork)

UiN_data_weights <- read.csv("N:/durable/Data_analyses/Libor/Social_Gradient_Mental_Health_Lifespan/data/UiN_data_IPAW")
warmth_linked_data_imp_raw <- read.csv("N:/durable/Data_analyses/Libor/Parental_Warmth/Data/warmth_linked_data_imp") %>% 
  merge(., UiN_data_weights, by = "id")
warmth_linked_data_raw <- read.csv("N:/durable/Data_analyses/Libor/Parental_Warmth/Data/YiN_warmth_linked_data") %>% 
  merge(., UiN_data_weights, by = "id")


# adjustment set
confounders_excl_gend <- " + baseline_age + ethnicity + siblings + chronic_condition + parental_education + parental_employment + parental_occupation + living_situation + parental_smoking + parental_alcoholuse + anxiety_1 + depression_1 + selfesteem_1 + loneliness_1 + smoking_1 + harmful_alcoholuse_1"

# preparing the dataset
warmth_linked_data_gend <- warmth_linked_data_imp_raw %>% 
  mutate(across(c(baseline_age, warmth_care, parental_occupation, starts_with(c("depression", "anxiety", "loneliness", "selfesteem", "harmful_alcoholuse", "soc_connections", "smoking")), antidepressants, anxiolytics),
                as.numeric),
         across(c(gender, ethnicity, siblings, chronic_condition, parental_education, parental_employment, living_situation, parental_alcoholuse, parental_smoking, living_sit_t3, employment_t3, education_t3),
                as.factor)) %>% 
  pivot_longer(names_to = "outcome",
               values_to = "score",
               cols = c(anxiety_5, depression_5, loneliness_5, selfesteem_5, harmful_alcoholuse_5, smoking_5, antidepressants, anxiolytics)) %>% 
  select(id, .imp, weights, 
         warmth_care,  
         baseline_age, gender, ethnicity, siblings, chronic_condition, 
         parental_education, parental_employment, parental_occupation, living_situation,
         starts_with("soc_connections"), living_sit_t3, employment_t3, education_t3,
         parental_smoking, parental_alcoholuse, 
         anxiety_1, depression_1, loneliness_1, selfesteem_1, harmful_alcoholuse_1, smoking_1,
         outcome, score)

longi_models_conti_gend <- warmth_linked_data_gend %>% 
  group_by(.imp, outcome) %>% 
  nest() %>% 
  filter(!(outcome == "smoking_5")) %>% 
  mutate(adj_model = map(.x = data,
                         ~ glm(as.formula(paste0("score ~ ", "warmth_care*gender", confounders)), family = "gaussian", data = .x, weights = .x$weights)),
         adj_est = map2(.x = adj_model,
                        .y = data,
                        ~ avg_comparisons(.x, variables = list(warmth_care = c(0,1)), by = "gender", vcov = "HC3", wts = .y$weights)),
         adj_est_female = map(.x = adj_est,
                              ~ .x[.x$gender == "female", ]),
         adj_est_male = map(.x = adj_est,
                            ~ .x[.x$gender == "male", ])) 

longi_models_bin_gend <- warmth_linked_data_gend %>% 
  group_by(.imp, outcome) %>% 
  nest() %>% 
  filter(outcome == "smoking_5") %>% 
  mutate(adj_model = map(.x = data,
                         ~ glm(as.formula(paste0("score ~ ", "warmth_care*gender", confounders)), binomial(link = "logit"), data = .x, weights = .x$weights)),
         adj_est = map2(.x = adj_model,
                        .y = data,
                        ~ avg_comparisons(.x, variables = list(warmth_care = c(0,1)), by = "gender", type = "response", vcov = "HC3", wts = .y$weights)),
         adj_est_female = map(.x = adj_est,
                              ~ .x[.x$gender == "female", ]),
         adj_est_male = map(.x = adj_est,
                            ~ .x[.x$gender == "male", ])) 

effect_est_gend <- select(longi_models_conti_gend, ends_with("male")) %>% 
  bind_rows(., select(longi_models_bin_gend, ends_with("male"))) %>% 
  pivot_longer(cols = c(adj_est_female, adj_est_male), names_to = "gender", values_to = "contrasts") %>% 
  group_by(gender, outcome) %>%  nest() %>% 
  mutate(contrasts = map(.x = data, ~ summary(pool(.x$contrasts), conf.int = TRUE))) %>% # pooling according to Rubin's rules
  select(contrasts) %>% unnest() %>% 
  select(gender, outcome, estimate, `2.5 %`, `97.5 %`) %>% 
  mutate(gender = ifelse(gender == "adj_est_female", "female", "male"),
         across(c(estimate, `2.5 %`, `97.5 %`), 
                ~ ifelse(outcome == "smoking_5", .x * 100, .x))) 
write.csv(effect_est_gend, "N:/durable/Data_analyses/Libor/Parental_Warmth/Results/Tables/effect_est_gend")

table_effect_est_gend <- effect_est_gend %>% 
  mutate(across(c(estimate, `2.5 %`, `97.5 %`), 
                ~ formatC(round(.x, 2), format = "f", digits = 2)),
         estimate = paste0(estimate, " (", `2.5 %`, ", ", `97.5 %`, ")")) %>% 
  select(gender, outcome, estimate) %>% 
  pivot_wider(names_from = "gender",
              values_from = "estimate")
write.csv(table_effect_est_gend, "N:/durable/Data_analyses/Libor/Parental_Warmth/Results/Tables/table_effect_est_gend")
