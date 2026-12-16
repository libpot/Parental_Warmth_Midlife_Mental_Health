#######################################################
### SENSITIVITY ANALYSIS: CODING OF PARENTAL WARMTH ###
#######################################################

#################################################################
### PARENTAL WARMTH AND MENTAL HEALTH & WELLBEING IN MIDLIFE ###
################################################################


# loading packages
library(devtools)
library(haven) # data loading
library(tidyverse) # data pre-processing
library(mice) # multiple imputation
library(marginaleffects) # average effects
library(CMAverse)
library(splines)

# loading the data
UiN_data_isei <- read.csv("N:/durable/Data_analyses/Libor/Social_Gradient_Mental_Health_Lifespan/data/UiN_data_isei")[,c("id","isei_orig")] 
UiN_data_orig <- read_sav("N:/durable/Data_analyses/Libor/data/UiN_regfile_030124.sav") %>% 
  left_join(., UiN_data_isei, by = "id")


YiN_warmth_data_sens <- UiN_data_orig %>% 
  # selecting participants
  filter(!is.na(id), # 0 observations without ID
         Type2_1 %in% c(1:8),
         partici1 == 1 & partici2 == 1 & (partici3 == 1 | partici4 == 1)) %>% 
  select(id,
         Gende1_1, gende, # gender (self-reported and register-based)
         Disa1_03, Disa1_05, # asthma, physical disability
         House1_1, House3_1, # living situation
         Sibli1_1, # number of siblings
         ParEd1_1:ParEd1_9, SOSBAK, # parents' education (self-reported and register-based))
         ParJo1_1, ParJo1_2,  # father's and mother's work status
         ParJo1_3, ParJo1_4,  # father's and mother's occupation
         Origi1p1, Origi1p2, Origi1p3, Origi1p4, # mother's and father's ethnic background
         Occup3_2, # employment status
         eduF1999, # educational attainment
         isei_orig, # occupational prestige
         Urban1_1, # urbanity
         PBI1_06:PBI1_10, # parental warmth/care (Parental Bonding Instrument)
         SPPA1cf1:SPPA1cf5, SPPA4cf1:SPPA4cf5, # close social connections
         Subst1p1, Subst1p2, Subst1p3, Subst3p4, Subst3p5, # parental alcohol use
         Smok3_02, Smok3_03, # parental smoking behavior
         Age1_1, Age2_1, Birth9_3, # individual's age and birth date
         starts_with(c("SCL1", "SCL5")) & !ends_with(c("tot")), # depression and anxiety symptoms
         starts_with(c("SPPA1", "SPPA5")) & contains("sw") & !ends_with(c("n", "m")), # self-esteem (self-worth)
         starts_with(c("UCLA1", "UCLA5")) & !ends_with("5") & !ends_with(c("n", "m")), # loneliness
         Subst1_1, Subst5a8, Subst5a9, Alco5_11:Alco5_16, # harmful alcohol use
         Smoke1_1, Smoke5_1) %>%  # smoking
  mutate(age_birth = 92 - Birth9_3,
         across(PBI1_06:PBI1_10, as.numeric),
         baseline_age = case_when(!is.na(Age1_1) ~ Age1_1, 
                                  is.na(Age1_1) ~ Age2_1 - 2, 
                                  is.na(Age1_1) & is.na(Age2_1) ~ age_birth),
         baseline_age = ifelse(baseline_age > 25, Age2_1 - 2, baseline_age), # re-coding non-sensical values
         gender = ifelse(is.na(Gende1_1), gende, Gende1_1),
         gender = ifelse(gender == 1, "female", "male"),
         chronic_condition = case_when(Disa1_05 == 1 | Disa1_03 == 1 ~ 1, 
                                       is.na(Disa1_05) & is.na(Disa1_03) ~ NA,
                                       TRUE ~ 0),
         ethnicity = case_when(Origi1p1 == 1 | Origi1p2 == 1 ~ "Norway-born",
                               Origi1p1 == 2 & Origi1p2 == 2 ~ "migrant"),
         living_situation = case_when(House1_1 %in% c(2,3,4,5,6,7,8) ~ "other",
                                      House1_1 == 1 ~ "with parents"),
         siblings = case_when(Sibli1_1 == 0 ~ "0",
                              Sibli1_1 == 1 ~ "1", 
                              Sibli1_1 == 2 ~ "2", 
                              Sibli1_1 >= 3 ~ "3+"),
         education_sr = case_when(ParEd1_7 %in% c(1,2,3) | ParEd1_6 %in% c(1,2,3) ~ "college/university",
                                  ParEd1_3 %in% c(1,2,3) | ParEd1_4 %in% c(1,2,3) | ParEd1_5 %in% c(1,2,3) | ParEd1_1 %in% c(1,2,3) | ParEd1_2 %in% c(1,2,3) ~ "lower",
                                  TRUE ~ NA),
         education_reg = case_when(SOSBAK %in% c(4,3) ~ "college/university",
                                   SOSBAK  %in% c(2,1) ~ "lower",
                                   SOSBAK == 9 ~ NA),
         parental_education = ifelse(is.na(education_reg), education_sr, education_reg),
         work_status_1f = case_when(ParJo1_1 %in% c(1,2) ~ "employed",
                                    ParJo1_1 %in% c(3,4,5,6) ~ "unemployed",
                                    TRUE ~ NA),
         work_status_1m = case_when(ParJo1_2 %in% c(1,2) ~ "employed",
                                    ParJo1_2 %in% c(3,4,5,6) ~ "unemployed",
                                    TRUE ~ NA),
         parental_occupation = isei_orig,
         parental_employment = case_when(work_status_1f == "employed"| work_status_1m == "employed" ~ "employed",
                                         is.na(work_status_1f) ~ work_status_1m,
                                         is.na(work_status_1m) ~ work_status_1f,
                                         work_status_1f == "unemployed" & work_status_1m == "unemployed" ~ "unemployed"),
         parental_alcoholuse = case_when(Subst1p1 %in% c(4,5) | Subst1p2 %in% c(4,5) | Subst1p3 %in% c(4,5) | Subst3p4 %in% c(4,5) | Subst3p5 %in% c(4,5) ~ "heavy use",
                                         Subst1p1 == 1 & Subst1p2 == 1 & Subst1p3 == 1 ~ "abstinence",
                                         Subst1p1 %in% c(2,3) | Subst1p2 %in% c(2,3) | Subst1p3 %in% c(1,2,3)  ~ "occasional/low use",
                                         TRUE ~ NA),
         parental_smoking = case_when(Smok3_02 %in% c(3,4) | Smok3_03 %in% c(3,4) ~ "daily smoking",
                                      Smok3_02 %in% c(1,2) | Smok3_03 %in% c(1,2) ~ "non-smoking",
                                      TRUE ~ NA),
         living_sit_t3 = case_when(House3_1 == 2 ~ 1,
                                   House3_1 %in% c(1,3,4,5) ~ 0),
         employment_t3 = case_when(Occup3_2 %in% c(1,2,3) ~ 1,
                                   Occup3_2 %in% c(4,5) ~ 0,
                                   Occup3_2 %in% c(6,7) ~ 2),
         education_t3 = case_when(eduF1999 %in% c(6,7,8) ~ 1,
                                  eduF1999 %in% c(1,2,3,4,5) ~ 0)) %>% 
  # re-coding  & reverse-coding some variables
  mutate(across(c(starts_with("UCLA") & ends_with(c("1", "2")),
                  ends_with(c("sw3", "sw4", "sw5")),
                  ends_with(c("cf4", "cf5")),
                  PBI1_07, PBI1_08),
                ~ 5 - .x),   # re-coding reverse items
         Subst5a8 = 6 - (1 + (Subst5a8 - 1) * (5 - 1) / (9 - 1)),
         across(starts_with("Smoke") & ends_with("_1"),
                ~ case_when(.x %in% c(1,2,3,4) ~ 0,
                            .x %in% c(5) ~ 1)))  %>% 
  # calculating scores for parental warmth, close social connections and mental health & well-being outcomes
  mutate(soc_connections_1 = rowMeans(select(., SPPA1cf1:SPPA1cf5), na.rm = T),
         soc_connections_4 = rowMeans(select(., SPPA4cf1:SPPA4cf5), na.rm = T),
         anxiety_1 = rowMeans(select(., SCL1_01:SCL1_06), na.rm = T), 
         anxiety_5 = rowMeans(select(., SCL5_01:SCL5_06), na.rm = T),
         depression_1 = rowMeans(select(., SCL1_07:SCL1_12), na.rm = T),
         depression_5 = rowMeans(select(., SCL5_07:SCL5_12), na.rm = T),
         selfesteem_1 = rowMeans(select(., SPPA1sw1:SPPA1sw5), na.rm = T),
         selfesteem_5 = rowMeans(select(., SPPA5sw1:SPPA5sw5), na.rm = T),
         loneliness_1 = rowMeans(select(., UCLA1_1:UCLA1_4), na.rm = T),
         loneliness_5 = rowMeans(select(., UCLA5_1:UCLA5_4), na.rm = T),
         smoking_1 = Smoke1_1,
         smoking_5 = Smoke5_1,
         harmful_alcoholuse_1 = Subst1_1,
         harmful_alcoholuse_5 = rowMeans(select(., c(Subst5a8, Subst5a9, Alco5_11:Alco5_16)), na.rm = T)) %>% 
  # standardization: calculating a POMP (percentage of maximum possible) scores
  mutate(across(c(starts_with(c("soc_connections", "depression", "anxiety", "loneliness", "selfesteem"))),
                ~ (.x - 1)/(4 - 1) * 100), # a 4-point Likert scale
         harmful_alcoholuse_1 = (harmful_alcoholuse_1 - 1)/(6 - 1) * 100, 
         harmful_alcoholuse_5 = (harmful_alcoholuse_5 - 1)/(5 - 1) * 100) %>%  
  # selecting final variables
  mutate(across(c(gender, ethnicity, chronic_condition, living_situation, 
                  parental_education, parental_employment, parental_alcoholuse, parental_smoking,
                  living_sit_t3, employment_t3, education_t3,
                  smoking_1, smoking_5),
                ~ as.factor(.x)),
         siblings = factor(siblings, ordered = T)) %>% 
  select(id,
         baseline_age, gender, ethnicity, chronic_condition, siblings, 
         parental_education, parental_employment, parental_occupation, living_situation,
         parental_alcoholuse, parental_smoking,
         living_sit_t3, employment_t3, education_t3,
         PBI1_06:PBI1_10,  
         starts_with(c("soc_connections", 
                       "anxiety", "depression", "selfesteem", "loneliness", "smoking", "harmful_alcoholuse")))
write.csv(YiN_warmth_data_sens, "N:/durable/Data_analyses/Libor/Parental_Warmth/Data/YiN_warmth_data")




###########################
### MULTIPLE IMPUTATION ###
###########################

# dry run for specifying predictors and imputation methods
init_imp <- mice(YiN_warmth_data_sens, maxit = 0)

# predictor matrix
predictor_matrix <- init_imp$predictorMatrix
predictor_matrix[,"id"] <- 0
predictor_matrix["id",] <- 0
# we are including all variables in imputation models

# imputation methods
imp_method <- init_imp$method
# predictive mean matching (pmm) for continuous data,
# logistic regression (logreg) for binary, and
# polytomous regression (polyreg) for un-ordered categorical, 

# MULTIPLE IMPUTATION
set.seed(12345)
Imp1 <- mice(YiN_warmth_data_sens, 
             m = 30, # number of imputed datasets
             maxit = 5, # number of iterations
             method = imp_method, 
             predictorMatrix = predictor_matrix)

# convergence diagnostics
plot(Imp1) 

YiN_warmth_data_sens_imp <- complete(Imp1, action = "long", include = FALSE)
# saving data: long-format
write.csv(YiN_warmth_data_sens_imp, "N:/durable/Data_analyses/Libor/Parental_Warmth/Data/YiN_warmth_data_sens_imp")



#####################
### MAIN ANALYSES ###

UiN_data_weights <- read.csv("N:/durable/Data_analyses/Libor/Social_Gradient_Mental_Health_Lifespan/data/UiN_data_IPAW")
YiN_warmth_data_sens_imp <- read.csv("N:/durable/Data_analyses/Libor/Parental_Warmth/Data/YiN_warmth_data_sens_imp") %>% 
  merge(., UiN_data_weights, by = "id")


# adjustment set
confounders <- " + baseline_age + gender + ethnicity + siblings + chronic_condition + parental_education + parental_employment + parental_occupation + living_situation + parental_smoking + parental_alcoholuse + anxiety_1 + depression_1 + selfesteem_1 + loneliness_1 + smoking_1 + harmful_alcoholuse_1"

# preparing the dataset
YiN_warmth_data_sens_imp <- YiN_warmth_data_sens_imp %>% 
  mutate(across(PBI1_06:PBI1_10, ~ case_when(.x %in% c(4) ~ 1,
                                             .x %in% c(1,2,3) ~ 0))) %>% 
  mutate(warmth_care = rowSums(select(., PBI1_06:PBI1_10))) %>% 
  mutate(warmth_care = (warmth_care - mean(warmth_care, na.rm = T))/sd(warmth_care, na.rm = T)) %>% 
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


longi_models_conti_warm_bin <- YiN_warmth_data_sens_imp %>% 
  group_by(.imp, outcome) %>% 
  nest() %>% 
  filter(!(outcome == "smoking_5")) %>% 
  mutate(unadj_model = map(.x = data,
                           ~ glm(score ~ warmth_care, family = "gaussian", data = .x, weights = .x$weights)),
         unadj_est = map2(.x = unadj_model,
                          .y = data,
                          ~ avg_comparisons(.x, variables = list(warmth_care = c(0,1)), vcov = "HC3", wts = .y$weights)),
         adj_model = map(.x = data,
                         ~ glm(as.formula(paste0("score ~ ", "warmth_care", confounders)), family = "gaussian", data = .x, weights = .x$weights)),
         adj_est = map2(.x = adj_model,
                        .y = data,
                        ~ avg_comparisons(.x, variables = list(warmth_care = c(0,1)), vcov = "HC3", wts = .y$weights))) 

longi_models_bin_warm_bin <- YiN_warmth_data_sens_imp %>% 
  group_by(.imp, outcome) %>% 
  nest() %>% 
  filter(outcome == "smoking_5") %>% 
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


effect_est_warm_bin <- select(longi_models_conti_warm_bin, ends_with("_est")) %>% 
  bind_rows(., select(longi_models_bin_warm_bin, ends_with("_est"))) %>% 
  pivot_longer(cols = c(unadj_est, adj_est), names_to = "effect", values_to = "contrasts") %>% 
  group_by(effect, outcome) %>%  nest() %>% 
  mutate(contrasts = map(.x = data, ~ summary(pool(.x$contrasts), conf.int = TRUE))) %>% # pooling according to Rubin's rules
  select(contrasts) %>% unnest() %>% 
  select(effect, outcome, estimate, `2.5 %`, `97.5 %`) %>% 
  mutate(effect = ifelse(effect == "unadj_est", "unadjusted", "adjusted"),
         across(c(estimate, `2.5 %`, `97.5 %`), 
                ~ ifelse(outcome == "smoking_5", .x * 100, .x))) 
write.csv(effect_est_warm_bin, "N:/durable/Data_analyses/Libor/Parental_Warmth/Results/Tables/effect_est_warm_bin")

table_effect_est_warm_bin <- effect_est_warm_bin %>% 
  mutate(across(c(estimate, `2.5 %`, `97.5 %`), 
                ~ formatC(round(.x, 2), format = "f", digits = 2)),
         estimate = paste0(estimate, " (", `2.5 %`, ", ", `97.5 %`, ")")) %>% 
  select(effect, outcome, estimate) %>% 
  pivot_wider(names_from = "effect",
              values_from = "estimate")
write.csv(table_effect_est_warm_bin, "N:/durable/Data_analyses/Libor/Parental_Warmth/Results/Tables/table_effect_est_warm_bin")




  