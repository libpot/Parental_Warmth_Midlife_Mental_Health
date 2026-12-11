###################################################################
### Parental warmth and mental health and well-being in midlife ###
###################################################################

##########################################
######### Data Pre-processing ###########
### British Cohort Study 1970 (BCS70) ###
#########################################


library(tidyverse)
library(haven)
library(mice) 

# loading BCS70 datasets
response_data_raw <- read_sav("C:/Users/hp/Desktop/PhD_Oslo/Research/UK_GER_cohort/BCS70/response_dataset.sav")
sweep_1_0_raw <- read_sav("C:/Users/hp/Desktop/PhD_Oslo/Research/UK_GER_cohort/BCS70/sweep_1_1970_0.sav")
sweep_2_5_mother_raw <- read_sav("C:/Users/hp/Desktop/PhD_Oslo/Research/UK_GER_cohort/BCS70/sweep_2_1975_5_mother.sav")
sweep_2_5_home_int_raw <- read_sav("C:/Users/hp/Desktop/PhD_Oslo/Research/UK_GER_cohort/BCS70/sweep_2_1975_5_home_int.sav")
sweep_2_5_deriv_raw <- read_sav("C:/Users/hp/Desktop/PhD_Oslo/Research/UK_GER_cohort/BCS70/sweep_2_1975_5_derived.sav")
sweep_2_5_tests_raw <- read_sav("C:/Users/hp/Desktop/PhD_Oslo/Research/UK_GER_cohort/BCS70/sweep_2_1975_5_tests.sav")
sweep_3_10_raw <- read_sav("C:/Users/hp/Desktop/PhD_Oslo/Research/UK_GER_cohort/BCS70/sweep_3_1980_10.sav")
sweep_3_10_tests_raw <- read_sav("C:/Users/hp/Desktop/PhD_Oslo/Research/UK_GER_cohort/BCS70/sweep_3_1980_10_tests.sav")
sweep_4_16_raw <- read_sav("C:/Users/hp/Desktop/PhD_Oslo/Research/UK_GER_cohort/BCS70/sweep_4_1986_16.sav")
sweep_6_29_raw <- read_sav("C:/Users/hp/Desktop/PhD_Oslo/Research/UK_GER_cohort/BCS70/sweep_6_1999_29.sav")
sweep_7_34_raw <- read_sav("C:/Users/hp/Desktop/PhD_Oslo/Research/UK_GER_cohort/BCS70/sweep_7_2004_34.sav")
sweep_8_38_raw <- read_sav("C:/Users/hp/Desktop/PhD_Oslo/Research/UK_GER_cohort/BCS70/sweep_8_2008_38.sav")
sweep_9_42_raw <- read_sav("C:/Users/hp/Desktop/PhD_Oslo/Research/UK_GER_cohort/BCS70/sweep_9_2012_42.sav")
sweep_10_46_raw <- read_sav("C:/Users/hp/Desktop/PhD_Oslo/Research/UK_GER_cohort/BCS70/sweep_10_2016_46.sav") 



# RESPONSE DATASET
response_data <- response_data_raw %>% 
  filter(!outcme10 %in% c(7,8)) %>%  # individuals who have not emigrated or died by Sweep 10 (n = 16,587)
  mutate(across(outcme01:outcme09, 
                ~ ifelse(.x == 1, 1, 0)),
         nonresponse_1_2 = as.numeric(rowSums(select(., outcme01:outcme02), na.rm = T) != 2),
         nonresponse_3_8 = as.numeric(rowSums(select(., outcme03:outcme08), na.rm = T) != 6)) %>% 
  select(bcsid, nonresponse_1_2, nonresponse_3_8)



### SWEEP 1 (birth) ###
sweep_1_0 <- sweep_1_0_raw %>% 
  filter(bcsid %in% c(response_data$bcsid)) %>%
  select(bcsid, 
         a0014, # father's social status
         a0166, # parity
         a0196, # menstruation
         a0297, # lactation
         a0190, # prenatal visits
         a0005a, # mother's age at birth
         a0029b, # contraception
         a0357, # delivery_location
         a0006a, a0007a) %>% # region of birth of mother and father
  mutate(a0014 = ifelse(a0014 %in% c(-2,7,8), NA, a0014)) %>% 
  mutate(migrant_background = case_when(a0006a %in% c(1:13) | a0007a %in% c(1:13) ~ "native-born parents",
                                        a0006a %in% c(14:20) & a0007a %in% c(14:20) ~ "foreign-born",
                                        a0006a %in% c(-3,-2) & a0007a %in% c(-3,-2) ~ NA),
         father_social_status = a0014,
         mother_age = ifelse(a0005a == -2, NA, a0005a),
         contraception = ifelse(a0029b %in% c(-3,-2,-1), NA, a0029b),
         delivery_location = case_when(a0357 %in% c(1,2) ~ "1",
                                        a0357 == 3 ~ "2",
                                        a0357 == 5 ~ "3",
                                        a0357 %in% c(0,4,6,7,8,9) ~ "4",
                                        TRUE ~ NA),
         parity = case_when(a0166 == 0 ~ "0",
                            a0166 == 1 ~ "1", 
                            a0166 == 2 ~ "2", 
                            a0166 >= 3 ~ "3+",
                            a0166 == -2 ~ NA),
         menstruation = ifelse(a0196 %in% c(-3,-2), NA, a0196),
         lactation = ifelse(a0297 %in% c(-3,-2), NA, a0297),
         prenatal_visits = ifelse(a0190 %in% c(-3,-2,-1), NA, a0190)) %>% 
  select(bcsid, migrant_background, 
         father_social_status, parity, menstruation, lactation, prenatal_visits, mother_age, contraception, delivery_location) # variables for handling non-response



### SWEEP 2 (age 5) ###
sweep_2_5 <- sweep_2_5_home_int_raw %>% 
  filter(bcsid %in% c(response_data$bcsid)) %>%
  select(bcsid, 
         e218, # accomodation type
         e220, # house tenure
         e246b, # father's origin
         e267b, # neighbourhood deprivation
         e258, e259) %>% # region of birth of mother and father 
  mutate(parental_smoking = case_when(e258 %in% c(2,3,4) | e259 %in% c(2,3,4) ~ "smokers",
                                      e258 == 1 & e259 == 1 ~ "non-smokers",
                                      TRUE ~ NA),
         accomodation_type_5 = case_when(e218 %in% c(-4,-3,-2,-1) ~ NA,
                                       e218 %in% c(5,6) ~ 5,
                                       e218 == 1 ~ 1, 
                                       e218 == 2 ~ 2,
                                       e218 == 3 ~ 3,
                                       e218 == 4 ~ 4),
         house_tenure = case_when(e220 %in% c(1,2) ~ "ownership",
                                  e220 %in% c(3,4,5,6,7) ~ "non-ownership",
                                  e220 %in% c(-4,-3,-2,-1) ~ NA),
         father_origin = case_when(e246b == 1 ~ 1,
                                   e246b == 2 ~ 2, 
                                   e246b %in% c(3,4,5,6,7) ~ 3,
                                   e246b %in% c(-4,-3,-2,-1) ~ NA),
         neighbourhood_depriv = ifelse(e267b == -4, NA, e267b)) %>% 
  select(bcsid, parental_smoking, accomodation_type_5, house_tenure, father_origin, neighbourhood_depriv)

sweep_2_5_tests <- sweep_2_5_tests_raw %>% 
  filter(bcsid %in% c(response_data$bcsid)) %>%
  mutate(across(c(f119, f100, f118, f121, f122), ~ ifelse(.x %in% c(-4,-3,-2,-1), NA, .x))) %>%
  mutate(test_score = f119) %>% 
  select(bcsid, test_score, f100, f118, f121, f122)

sweep_2_5_deriv <- sweep_2_5_deriv_raw %>%
  mutate(bcsid = BCSID) %>% 
  filter(bcsid %in% c(response_data$bcsid)) %>%
  mutate(BD2READ = ifelse(BD2READ %in% c(-4,-3,-2,-1), NA, BD2READ)) %>%
  select(bcsid, BD2READ)

sweep_2_5_cogn_func <- merge(sweep_2_5_tests, sweep_2_5_deriv, by = "bcsid") %>% 
  select(bcsid, f100, f118, f121, f122, BD2READ) %>% 
  na.exclude()
pca <- prcomp(sweep_2_5_cogn_func[,-1], center = TRUE, scale. = TRUE)
sweep_2_5_cogn_func$cong_func_1pca <- pca[["x"]][, 1]

sweep_2_5_tests <- left_join(sweep_2_5_tests, sweep_2_5_cogn_func, by = "bcsid") %>% 
  select(bcsid, test_score, cong_func_1pca)



### SWEEP 3 (age 10) ###
sweep_3_10 <- sweep_3_10_raw %>% 
  filter(bcsid %in% c(response_data$bcsid)) %>%
  select(bcsid,
         a2.1, # country of birth
         c1.1:c1.22, # father's and mother's education
         c3.4, c3.11, # father's and mother's social class
         c2.3, c2.5, c2.11, c2.13, c2.1, c2.9, c8.10, # father's and mother's employment status
         a7, # living situation
         a4a.42, # number of children 
         m13, # medication condition
         k052, # smoking
         m254:m276, # mother's psychological distress
         m43:m61, # Rutter's scale: hyperactivity, emotional and behavioral functioning
         d2, # house_ownership 
         d1.1, # accomodation type
         sex10) %>%  # sex
  mutate(across(c(c3.4, c3.11), ~ ifelse(.x %in% c(8,9), NA, .x)),
         a4a.42 = a4a.42 - 1) %>% 
  mutate(gender = case_when(sex10 == 1 ~ "male",
                            sex10 == 2 ~ "female",
                            sex10 == 3 ~ NA),
         country_birth = case_when(a2.1 == 1 ~ "England",
                                   a2.1 == 2 ~ "Wales",
                                   a2.1 == 2 ~ "Scotland"),
         house_ownership = case_when(d2 == 1 ~ 1,
                                     d2 == 2 ~ 2,
                                     d2 == 3 ~ 3,
                                     d2 %in% c(4,5) ~ 4,
                                     d2 == 6 ~ 5, 
                                     d2 == 7 ~ NA),
         accomodation_type_10 = case_when(d1.1 == 1 ~ 1,
                                          d1.1 == 4 ~ 2,
                                          d1.1 %in% c(2,3,5) ~ 3),
         hyperactivity = rowMeans(select(., m43,m44,m53,m54,m55,m57), na.rm = T),
         behavioral_problems = rowMeans(select(., m45,m46,m47,m50,m52,m56,m60,m61), na.rm = T),
         emotional_problems = rowMeans(select(., m48,m49,m51,m58,m59), na.rm = T),
         education = case_when(c1.6 == 1 | c1.17 == 1 ~ "degree",
                               (c1.1 == 1 | c1.2 == 1 | c1.3 == 1 | c1.4 == 1 | c1.5 == 1 | c1.7 == 1 | c1.9 == 1) & (c1.12 == 1 | c1.13 == 1 | c1.14 == 1 | c1.15 == 1 | c1.16 == 1 | c1.18 == 1 | c1.20 == 1) ~ "lower",  
                               TRUE ~ NA),
         social_class = rowMeans(select(., c3.4, c3.11), na.rm = T),
         employment_status = case_when((c2.3 == 1| c2.5 == 1) & (c2.11 == 1 | c2.13 == 1) | c8.10 == 1 ~ "both unemployed",
                                       c2.1 == 1 | c2.9 == 1 ~ "employed",
                                       TRUE ~ NA),
         living_situation = case_when(a7 == 1 ~ "both parents",
                                      a7 == 2 ~ "other"),
         children_household = case_when(a4a.42 == 0 ~ "0", 
                                        a4a.42 == 1 ~ "1", 
                                        a4a.42 == 2 ~ "2", 
                                        a4a.42 >= 3 ~ "3+"),
         chronic_condition = case_when(m13 == 1 ~ 1,
                                       m13 == 2 ~ 0),
         smoking_adol = case_when(k052 == 1 ~ 1,
                                  k052 %in% c(2,3) ~ 0),
         mother_distress = rowMeans(select(., m254:m276), na.rm = T)) %>% 
  select(bcsid, gender, education, social_class, employment_status, living_situation, children_household,
         chronic_condition,
         smoking_adol, hyperactivity, behavioral_problems, emotional_problems,
         mother_distress,
         house_ownership, accomodation_type_10)

sweep_3_10_tests <- sweep_3_10_tests_raw %>% 
  filter(bcsid %in% c(response_data$bcsid)) %>%  
  mutate(reading_test = bd3rdage,
         math_score = bd3maths) %>% 
  select(bcsid, reading_test, math_score) 



### SWEEP 4 (age 16) ###
sweep_4_16 <- sweep_4_16_raw %>% 
  filter(bcsid %in% c(response_data$bcsid)) %>%  # or 11,041 if excl. emigrated/died 
  select(bcsid, 
         c5o2, c5o3, c5o6, c5o7, c5o19, # depressive symptoms
         c5o5, c5o8, c5o12, c5o13, c5o15, c5o16, c5o21, # anxiety symptoms
         hd14, # harmful alcohol use
         f44, # smoking behavior
         gb1.3, gb1.5, gb1.6, gb1.8, # parental warmth
         pg8.2, pg8.3) %>%  # parental alcohol use
  mutate(across(c(gb1.3, gb1.5, gb1.6, gb1.8),
                ~ case_when(.x == 2 ~ 0,
                            .x == 1 ~ 1,
                            .x %in% c(-1, -2) ~ NA))) %>% 
  mutate(gb1.5 = case_when(gb1.5 == 1 ~ 0, gb1.5 == 0 ~ 1)) %>% 
  mutate(warmth = rowMeans(select(., gb1.3, gb1.5, gb1.6, gb1.8), na.rm = T),
         warmth = (warmth - 0)/(1 - 0) * 100,
         warmth = (warmth - mean(warmth, na.rm = T))/sd(warmth, na.rm = T),
         parental_alcoholuse = case_when(pg8.2 == 1 & pg8.3 == 1 ~ "abstinent",
                                         pg8.2 == 6 | pg8.3 == 6 ~ "heavy",
                                         is.na(pg8.2) & is.na(pg8.3) ~ NA,
                                         TRUE ~ "low-to-moderate"),
         depression_16 = rowMeans(select(., c5o2:c5o19), na.rm = T),
         anxiety_16 = rowMeans(select(., c5o5:c5o21), na.rm = T), 
         harmful_alcohol_use_16 = ifelse(hd14 == 6, 1, hd14), 
         smoking_16 = case_when(f44 %in% c(3,4) ~ 1, 
                                f44 %in% c(0,1,2) ~ 0)) %>% 
  mutate(across(c(depression_16, anxiety_16), ~ 100 - (.x - 1)/(3 - 1) * 100), # POMP-standardization
         harmful_alcohol_use_16 = (harmful_alcohol_use_16 - 1)/(5 - 1) * 100) %>% 
  select(bcsid, warmth, 
         parental_alcoholuse, 
         depression_16, anxiety_16, harmful_alcohol_use_16, smoking_16)



### SWEEP 6 (age 29) ###
sweep_6_29 <- sweep_6_29_raw %>% 
  filter(bcsid %in% c(response_data$bcsid)) %>%
  select(bcsid, 
         vote97, # voting
         othskin) %>% # skin problems
  mutate(skin_problems = ifelse(othskin %in% c(8,9), NA, othskin),
         voting = ifelse(vote97 %in% c(8,9), NA, vote97)) %>% 
  select(bcsid, skin_problems, voting)

### SWEEP 7 (age 34) ###
sweep_7_34 <- sweep_7_34_raw %>% 
  filter(bcsid %in% c(response_data$bcsid)) %>%
  mutate(address_residence = b7nrmal) %>% 
  select(bcsid, address_residence)

### SWEEP 8 (age 38) ###
sweep_8_38 <- sweep_8_38_raw %>% 
  filter(bcsid %in% c(response_data$bcsid)) %>%
  mutate(parent_consent = b8parent, 
         children = b8chd006) %>% 
  select(bcsid, parent_consent, children)

### SWEEP 9 (age 42) ###
sweep_9_42 <- sweep_9_42_raw %>% 
  filter(BCSID %in% c(response_data$bcsid)) %>%
  mutate(test_score_midlife = B9VSCORE,
         bcsid = BCSID) %>% 
  select(bcsid, test_score_midlife)



### SWEEP 10 (age 46) ###
sweep_10_46 <- sweep_10_46_raw %>% 
  mutate(bcsid = BCSID) %>% 
  filter(bcsid %in% c(response_data$bcsid)) %>%  # or 8,580 if excl. emigrated/died 
  select(bcsid, 
         B10Q8B, B10Q8D, # anxiety symptoms
         B10Q8A, B10Q8C, B10Q8E, B10Q8F, B10Q8G, B10Q8H, B10Q8I, # depressive symptoms
         B10Q1A:B10Q1N, BD10WEMWB, # psychological well-being
         B10LIFST1, B10LIFST2, # life satisfaction
         B10DRKFQ, B10DRKDY, B10DRKST, B10DRKFL, B10DRKWR, BD10AUDIT, # harmful alcohol use
         B10SMOKIG) %>%  # smoking 
  mutate(across(starts_with(c("B10Q", "B10LIFST", "B10DRK", "B10SMOKIG")),  
                ~ ifelse(.x %in% c(-9, -8, -1), NA, .x)),
         across(c(B10Q8B, B10Q8C, B10Q8F, B10Q8G, B10Q8I), 
                ~ 7 - .x)) %>% 
  mutate(anxiety = rowMeans(select(., B10Q8B,B10Q8D), na.rm = T), 
         depression = rowMeans(select(., B10Q8A:B10Q8I), na.rm = T),
         psychological_wellbeing = rowMeans(select(., B10Q1A:B10Q1N), na.rm = T),
         life_satisfaction = rowMeans(select(., B10LIFST1,B10LIFST2), na.rm = T), 
         harmful_alcohol_use = rowMeans(select(., B10DRKFQ:B10DRKWR), na.rm = T),
         smoking = case_when(B10SMOKIG == 4 ~ 1, 
                             B10SMOKIG %in% c(1,2,3) ~ 0)) %>% 
  select(bcsid, anxiety, depression, psychological_wellbeing, life_satisfaction, harmful_alcohol_use, smoking) %>% 
  mutate(across(c(depression, anxiety),
         ~ (.x - 1)/(6 - 1) * 100), # transforming to POMP (percentage of maximum possible) scores
         life_satisfaction = (life_satisfaction - 1)/(11 - 1) * 100,
         psychological_wellbeing = (psychological_wellbeing - 1)/(5 - 1) * 100,
         harmful_alcohol_use = (harmful_alcohol_use - 1)/(4.6 - 1) * 100) 
         


### MERGED BCS70 DATA ###
bcs70_dfs <- list(response_data, sweep_1_0, sweep_2_5, sweep_2_5_tests, sweep_3_10, sweep_3_10_tests, sweep_4_16, sweep_6_29, sweep_7_34, sweep_8_38, sweep_9_42, sweep_10_46)
bcs70_data <- Reduce(function(x, y) left_join(x, y, by = "bcsid"), bcs70_dfs) %>% 
  mutate(across(c(father_social_status, prenatal_visits, mother_age, test_score, cong_func_1pca, social_class,
                  hyperactivity, emotional_problems, behavioral_problems, mother_distress,
                  reading_test, math_score, warmth, test_score_midlife,
                  depression_16, anxiety_16, harmful_alcohol_use_16,
                  anxiety, depression, psychological_wellbeing, life_satisfaction, harmful_alcohol_use),
                as.numeric),
         children_household = factor(children_household, ordered = T),
         across(c(bcsid,nonresponse_1_2, nonresponse_3_8, migrant_background, 
                  parity, menstruation, lactation, contraception, delivery_location,
                  parental_smoking, accomodation_type_5, house_tenure, father_origin, neighbourhood_depriv, 
                  gender, education, employment_status, living_situation, chronic_condition, 
                  smoking_adol, house_ownership, accomodation_type_10, parent_consent,
                  parental_alcoholuse, skin_problems, voting, address_residence, children, smoking, smoking_16),
                as.factor))
write.csv(bcs70_data, "C:/Users/hp/Desktop/PhD_Oslo/Research/Parental_warmth/Data/bcs70_warmth_data")
bcs70_data <- read.csv("C:/Users/hp/Desktop/PhD_Oslo/Research/Parental_warmth/Data/bcs70_warmth_data")



### SAMPLE CHARACTERISTICS ###

sample_characteristics_cat <- bcs70_data %>% 
  select(gender, migrant_background, chronic_condition, children_household, 
         education, employment_status, living_situation,         
         parental_alcoholuse, parental_smoking, 
         smoking_adol, smoking, smoking_16) %>% 
  mutate(across(everything(), as.character)) %>% 
  pivot_longer(everything()) %>% 
  filter(!is.na(value)) %>% 
  count(name, value) %>% 
  group_by(name) %>% 
  mutate(prop = formatC(round(n/sum(n)*100, 2), format = "f", digits = 2),
         stat = paste(n, paste0("(", prop, ")"))) %>% 
  select(name, value, stat) 

sample_characteristics_conti <- bcs70_data %>% 
  select(social_class,
         hyperactivity, behavioral_problems, emotional_problems,
         anxiety_16, depression_16, harmful_alcohol_use_16,
         anxiety, depression, psychological_wellbeing, life_satisfaction, harmful_alcohol_use) %>% 
  pivot_longer(everything()) %>% 
  group_by(name) %>% 
  summarise(stat = paste0(formatC(round(mean(value, na.rm = TRUE), 2), format = "f", digits = 2), " (", 
                          formatC(round(sd(value, na.rm = TRUE), 2), format = "f", digits = 2), ")"),
            min_max = paste0(formatC(round(min(value, na.rm = TRUE), 0), format = "f", digits = 0), " to ", 
                             formatC(round(max(value, na.rm = TRUE), 0), format = "f", digits = 0)))

sample_characteristics <- rbind(sample_characteristics_cat, sample_characteristics_conti) %>% 
  mutate(name = factor(name, levels = c("gender", "migrant_background", "chronic_condition", "children_household", 
                                        "education", "employment_status", "social_class", "living_situation",         
                                        "parental_alcoholuse", "parental_smoking",
                                        "smoking_adol", "hyperactivity", "behavioral_problems", "emotional_problems",
                                        "anxiety_16", "depression_16", "harmful_alcohol_use_16", "smoking_16",  
                                        "anxiety", "depression", 
                                        "psychological_wellbeing", "life_satisfaction", 
                                        "harmful_alcohol_use", "smoking"), ordered = TRUE)) %>% 
  arrange(name)
write.csv(sample_characteristics, "C:/Users/hp/Desktop/PhD_Oslo/Research/Parental_warmth/Results/Tables/BCS_sample_characteristics")



### MISSING DATA EXPLORATION ###

missing_props <- bcs70_data %>% 
  select(c(gender, migrant_background, chronic_condition, children_household, 
           education, employment_status, social_class, living_situation, 
           parental_alcoholuse, parental_smoking,
           warmth,
           smoking_adol, hyperactivity, behavioral_problems, emotional_problems,
           anxiety, depression, psychological_wellbeing, life_satisfaction, smoking, harmful_alcohol_use)) %>% 
  summarise(across(everything(), ~ round(mean(is.na(.))*100))) %>% 
  pivot_longer(cols = everything(),
               names_to = "variable",
               values_to = "value")  

write.csv(missing_props, "C:/Users/hp/Desktop/PhD_Oslo/Research/Parental_warmth/Results/Tables/BCS_missing_props")




### MULTIPLE IMPUTATIONS ###

# dry run for specifying predictors and imputation methods
init_imp <- mice(bcs70_data, maxit = 0)

# predictor matrix
predictor_matrix <- init_imp$predictorMatrix
predictor_matrix[,"bcsid"] <- 0
auxiliary_variables <- c("bcsid", "nonresponse_1_2", "nonresponse_3_8", "father_social_status", "parity", "prenatal_visits", "menstruation", "lactation", "menstruation", "mother_age", "contraception", "delivery_location", "accomodation_type_5", "father_origin", "neighbourhood_depriv", "test_score", "house_ownership", "accomodation_type_10", "reading_test", "math_score", "skin_problems", "voting", "address_residence", "parent_consent", "children", "test_score_midlife")
# don't impute auxiliary variables for time-computational reasons
predictor_matrix[auxiliary_variables,] <- 0

# imputation methods
imp_method <- init_imp$method
imp_method[c("migrant_background", "parental_smoking", "house_tenure", "gender", "education", "employment_status", "living_situation", "chronic_condition", "smoking_adol", "smoking", "smoking_16")] <- "logreg"
imp_method[c("children", "parental_alcoholuse")] <- "polyreg"
imp_method[c("father_social_status", "cong_func_1pca", "social_class", "hyperactivity", "emotional_problems", "behavioral_problems", "mother_distress", "warmth", "depression_16", "anxiety_16", "harmful_alcohol_use_16", "anxiety", "depression", "psychological_wellbeing", "life_satisfaction", "harmful_alcohol_use")] <- "pmm"

# predictive mean matching (pmm) for continuous data,
# logistic regression (logreg) for binary, and
# polytomous regression (polyreg) for un-ordered categorical, 

# MULTIPLE IMPUTATION
set.seed(12345)
Imp1 <- mice(bcs70_data, 
             m = 50, 
             maxit = 5, 
             method = imp_method, 
             predictorMatrix = predictor_matrix)

# convergence diagnostics
plot(Imp1) 
bcs70_data_imp_ext <- complete(Imp1, "long")

# saving data: long-format
write.csv(bcs70_data_imp_ext, "C:/Users/hp/Desktop/PhD_Oslo/Research/Parental_warmth/Data/bcs70_data_imp_ext")



### SCALE RELIABILITY: Parental warmth
warmth_4i <- ' outcome =~ gb1.3 + gb1.5 + gb1.6 + gb1.8'

warmth_data <- sweep_4_16_raw %>% 
  select(gb1.3, gb1.5, gb1.6, gb1.8) %>%  
  mutate(across(c(gb1.3, gb1.5, gb1.6, gb1.8),
                ~ case_when(.x == 2 ~ 0,
                            .x == 1 ~ 1,
                            .x %in% c(-1, -2) ~ NA))) %>% 
  mutate(gb1.5 = case_when(gb1.5 == 1 ~ 0, gb1.5 == 0 ~ 1)) 

cfa_warmth <- lavaan::cfa(model = warmth_4i,
                          data = warmth_data,
                          estimator = "WLSMV",
                          ordered = TRUE)

omega <- semTools::reliability(cfa_warmth)["omega",]
