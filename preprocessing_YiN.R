#################################################################
### PARENTAL WARMTH AND MENTAL HEALTH & WELLBEING IN MIDLIFE ###
################################################################

### DATA PRE-PROCESSING ###


# loading packages
library(haven) # data loading
library(tidyverse) # data pre-processing
library(mice) # multiple imputation

# loading the data
UiN_data_isei <- read.csv("N:/durable/Data_analyses/Libor/Social_Gradient_Mental_Health_Lifespan/data/UiN_data_isei")[,c("id","isei_orig")] 
UiN_data_orig <- read_sav("N:/durable/Data_analyses/Libor/data/UiN_regfile_030124.sav") %>% 
  left_join(., UiN_data_isei, by = "id")
NorPD_UiO_agg_orig <- read_sav("N:/durable/Data_analyses/Libor/Chronic_Loneliness_Health_Adulthood/Data/NorPD_UiO_disaggregated_300316.sav")




YiN_warmth_data <- UiN_data_orig %>% 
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
  mutate(warmth_care = rowMeans(select(., PBI1_06:PBI1_10), na.rm = T),
         warmth_care = (warmth_care - 1)/(4 - 1) * 100,
         soc_connections_1 = rowMeans(select(., SPPA1cf1:SPPA1cf5), na.rm = T),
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
         harmful_alcoholuse_5 = (harmful_alcoholuse_5 - 1)/(5 - 1) * 100,
         warmth_care = (warmth_care - mean(warmth_care, na.rm = T))/sd(warmth_care, na.rm = T)) %>%  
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
         warmth_care,  
         starts_with(c("soc_connections", 
                       "anxiety", "depression", "selfesteem", "loneliness", "smoking", "harmful_alcoholuse")))
write.csv(YiN_warmth_data, "N:/durable/Data_analyses/Libor/Parental_Warmth/Data/YiN_warmth_data")


### Prescriptions for psychiatric medications ###
NorPD_tidy <- NorPD_UiO_agg_orig %>% 
  select(id, UtleveringsDato, ATCKode, OrdinasjonAntallDDD) %>% 
  mutate(across(c(UtleveringsDato, ATCKode), 
                ~ ifelse(.x == "", NA, .x))) %>% 
  transmute(id = id,
            date = as_date(UtleveringsDato),
            atc = ATCKode,
            ddd = as.numeric(gsub(",", ".", OrdinasjonAntallDDD)))

NorPD_outcomes <- NorPD_tidy %>%
  filter(date >= '2006-09-1') %>% 
  mutate(med_out = as.factor(case_when(grepl("^N06A", atc) ~ "antidepressants",
                                       grepl("^N05B", atc) ~ "anxiolytics"))) %>%
  filter(!is.na(med_out)) %>% 
  group_by(id, med_out) %>% 
  arrange(id, date, med_out) %>%    
  mutate(two_prescr_12m = as.numeric((date - lag(date)) <= 365), 
         ddd_100_12m = map_dbl(date, ~ as.numeric(sum(ddd[date >= .x - months(12) & date <= .x], na.rm = TRUE) >= 100)),
         event = as.numeric(two_prescr_12m | ddd_100_12m)) %>% 
  ungroup() %>% 
  mutate(event = ifelse(is.na(event), 0, event)) %>%
  group_by(id, med_out) %>% 
  arrange(id, date, med_out) %>%    
  summarise(event = as.numeric(sum(event, na.rm = T) >= 1)) %>% 
  ungroup() %>% 
  filter(event == 1) %>% 
  pivot_wider(names_from = med_out, 
              values_from = event) %>% 
  mutate(across(antidepressants:anxiolytics, ~ ifelse(is.na(.x), 0, .x)))
write.csv(NorPD_outcomes, "N:/durable/Data_analyses/Libor/Parental_Warmth/Data/YiN_warmth_NorPD_data")

NorPD_linkage <- NorPD_UiO_agg_orig %>% 
  distinct_at(vars(id), .keep_all = T) %>% 
  left_join(NorPD_outcomes, by = "id") %>% 
  mutate(across(c(Age1_1, Bank1_1, Weigh2_1, Weigh3_1, Heigh4_1, Weigh4_1), as.character),
         norpd_id = id) %>% 
  select(norpd_id, antidepressants, anxiolytics, Age1_1, Bank1_1, Weigh2_1, Weigh3_1, Heigh4_1, Weigh4_1) %>% 
  mutate(across(Age1_1:Weigh4_1, ~ ifelse(is.na(.x), "NA", .x)),
         combi = paste(Age1_1, Bank1_1, Weigh2_1, Weigh3_1, Heigh4_1, Weigh4_1, sep = "_")) %>% 
  select(norpd_id, combi, antidepressants, anxiolytics) %>% 
  mutate(across(antidepressants:anxiolytics, ~ ifelse(is.na(.x), 0, .x)))

UiN_data_orig_link <- UiN_data_orig %>%
  filter(Conse4_1 == 1) %>% 
  mutate(across(c(Age1_1, Bank1_1, Weigh2_1, Weigh3_1, Heigh4_1, Weigh4_1), as.character)) %>% 
  select(id, Age1_1, Bank1_1, Weigh2_1, Weigh3_1, Heigh4_1, Weigh4_1) %>% 
  mutate(across(Age1_1:Weigh4_1, ~ ifelse(is.na(.x), "NA", .x))) %>% 
  mutate(combi = paste(Age1_1, Bank1_1, Weigh2_1, Weigh3_1, Heigh4_1, Weigh4_1, sep = "_")) %>% 
  select(id, combi)

NorPD_linked_outcomes <- left_join(UiN_data_orig_link, NorPD_linkage, by = "combi")[, c("id", "antidepressants", "anxiolytics")] %>% 
  mutate(across(c(antidepressants, anxiolytics), ~ as.factor(.x)))
YiN_warmth_linked_data <- left_join(YiN_warmth_data, NorPD_linked_outcomes, by = "id")
write.csv(YiN_warmth_linked_data, "N:/durable/Data_analyses/Libor/Parental_Warmth/Data/YiN_warmth_linked_data")





##############################
### SAMPLE CHARACTERISTICS ###
##############################

sample_characteristics_cat <- YiN_warmth_linked_data %>% 
  mutate(siblings = factor(siblings, ordered = F)) %>% 
  select(gender, ethnicity, chronic_condition, siblings,  
         parental_education, parental_employment, living_situation,
         parental_alcoholuse, parental_smoking,
         antidepressants, anxiolytics,
         smoking_1) %>% 
  mutate(across(everything(), as.factor)) %>% 
  pivot_longer(everything()) %>% 
  filter(!is.na(value)) %>% 
  count(name, value) %>% 
  group_by(name) %>% 
  mutate(prop = formatC(round(n/sum(n)*100, 2), format = "f", digits = 2),
         stat = paste(n, paste0("(", prop, ")"))) %>% 
  select(name, value, stat) 

sample_characteristics_conti <- YiN_warmth_data %>% 
  select(parental_occupation,
         anxiety_1, depression_1, selfesteem_1, soc_connections_1, loneliness_1, harmful_alcoholuse_1) %>% 
  pivot_longer(everything()) %>% 
  group_by(name) %>% 
  summarise(stat = paste0(formatC(round(mean(value, na.rm = TRUE), 2), format = "f", digits = 2), " (", 
                          formatC(round(sd(value, na.rm = TRUE), 2), format = "f", digits = 2), ")"),
            median = formatC(round(median(value, na.rm = TRUE), 2), format = "f", digits = 2),
            min_max = paste0(formatC(round(min(value, na.rm = TRUE), 0), format = "f", digits = 0), " to ", 
                             formatC(round(max(value, na.rm = TRUE), 0), format = "f", digits = 0)))

sample_characteristics <- rbind(sample_characteristics_cat, sample_characteristics_conti) %>%
  mutate(name = factor(name, levels = c("gender", "ethnicity", "chronic_condition", "siblings", 
                                        "parental_education", "parental_employment", "parental_occupation", "living_situation",
                                        "parental_alcoholuse", "parental_smoking",
                                        "soc_connections_1",
                                        "anxiety_1", "depression_1",  "selfesteem_1", "loneliness_1", "smoking_1", "harmful_alcoholuse_1", "antidepressants", "anxiolytics"), ordered = TRUE)) %>%
  arrange(name) %>% 
  select(-median) 
write.csv(sample_characteristics, "N:/durable/Data_analyses/Libor/Parental_Warmth/Results/Tables/sample_characteristics")

 








################################
### MISSING DATA EXPLORATION ###
################################

missing_proportions_long <- YiN_warmth_linked_data %>% 
  select(-id) %>% 
  summarise(across(everything(), ~ round(mean(is.na(.))*100))) %>% 
  pivot_longer(cols = everything(),
               names_to = "variable",
               values_to = "value")  

missing_proportions_long %>% arrange(desc(value))

missing_proportions_table <- missing_proportions_long %>% 
  mutate(variable = ifelse(grepl("\\d$", variable), variable, paste0(variable, "_1"))) %>%
  separate(variable, into = c("name", "wave"), sep = "_(?=\\d+$)") %>% 
  pivot_wider(names_from = "wave",
              values_from = "value") 
write.csv(missing_proportions_table, "N:/durable/Data_analyses/Libor/Parental_Warmth/Results/Tables/missing_prop")





###########################
### MULTIPLE IMPUTATION ###
###########################

library(mice)
# dry run for specifying predictors and imputation methods
init_imp <- mice(YiN_warmth_linked_data, maxit = 0)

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
Imp1 <- mice(YiN_warmth_linked_data, 
             m = 30, # number of imputed datasets
             maxit = 5, # number of iterations
             method = imp_method, 
             predictorMatrix = predictor_matrix)

# convergence diagnostics
plot(Imp1) 

warmth_linked_data_imp <- complete(Imp1, action = "long", include = FALSE)
# saving data: long-format
write.csv(warmth_linked_data_imp, "N:/durable/Data_analyses/Libor/Parental_Warmth/Data/warmth_linked_data_imp")
