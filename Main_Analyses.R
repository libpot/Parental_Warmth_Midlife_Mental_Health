###################################################################
### Parental warmth and mental health and well-being in midlife ###
###################################################################

##########################################
############ Main Analyses ##############
### British Cohort Study 1970 (BCS70) ###
#########################################



library(tidyverse)
library(haven)
library(mice) 
library(marginaleffects)

bcs70_data_imp_raw <- read.csv("C:/Users/hp/Desktop/PhD_Oslo/Research/Parental_warmth/Data/bcs70_data_imp")

# adjustment set
confounders <- "+ gender + migrant_background + children_household + chronic_condition + education + employment_status + social_class + living_situation + parental_smoking + parental_alcoholuse + smoking_adol + hyperactivity + behavioral_problems + emotional_problems"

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

longi_models_conti <- bcs70_data_imp %>% 
  group_by(.imp, outcome) %>% 
  nest() %>% 
  filter(outcome != "smoking") %>% 
  mutate(unadj_model = map(.x = data,
                           ~ glm(score ~ warmth, family = "gaussian", data = .x)),
         unadj_est = map(.x = unadj_model,
                         ~ avg_comparisons(.x, variables = list(warmth = c(0,1)), vcov = "HC3")),
         adj_model = map(.x = data,
                         ~ glm(as.formula(paste0("score ~ ", "warmth", confounders)), family = "gaussian", data = .x)),
         adj_est = map(.x = adj_model,
                       ~ avg_comparisons(.x, variables = list(warmth = c(0,1)), vcov = "HC3")))

longi_models_bin <- bcs70_data_imp %>% 
  group_by(.imp, outcome) %>% 
  nest() %>% 
  filter(outcome == "smoking") %>% 
  mutate(unadj_model = map(.x = data,
                           ~ glm(score ~ warmth, family = binomial(link = "logit"), data = .x)),
         unadj_est = map(.x = unadj_model,
                         ~ avg_comparisons(.x, type = "response", variables = list(warmth = c(0,1)), vcov = "HC3")),
         adj_model = map(.x = data,
                         ~ glm(as.formula(paste0("score ~ ", "warmth", confounders)), family = binomial(link = "logit"), data = .x)),
         adj_est = map(.x = adj_model,
                       ~ avg_comparisons(.x, type = "response", variables = list(warmth = c(0,1)), vcov = "HC3")))


effect_est <- select(longi_models_conti, ends_with("_est")) %>% 
  bind_rows(., select(longi_models_bin, ends_with("_est"))) %>% 
  pivot_longer(cols = unadj_est:adj_est, names_to = "effect", values_to = "contrasts") %>% 
  group_by(effect, outcome) %>%  nest() %>% 
  mutate(contrasts = map(.x = data, ~ summary(pool(.x$contrasts), conf.int = TRUE))) %>% # pooling according to Rubin's rules
  select(contrasts) %>% unnest() %>% 
  select(effect, outcome, estimate, `2.5 %`, `97.5 %`) %>% 
  mutate(across(c(estimate, `2.5 %`, `97.5 %`), 
                ~ ifelse(outcome == "smoking", .x*100, .x)))
write.csv(effect_est, "C:/Users/hp/Desktop/PhD_Oslo/Research/Parental_warmth/Results/Tables/effect_est")

table_effect_est <- effect_est %>% 
  mutate(across(c(estimate, `2.5 %`, `97.5 %`), 
                ~ ifelse(outcome %in% c("life_satisfaction", "psychological_wellbeing"), -.x, .x)),
         across(c(estimate, `2.5 %`, `97.5 %`), 
                ~ formatC(round(.x, 2), format = "f", digits = 2)),
         estimate = paste0(estimate, " (", `2.5 %`, ", ", `97.5 %`, ")")) %>% 
  select(effect, outcome, estimate) %>% 
  pivot_wider(names_from = "effect",
              values_from = "estimate")
write.csv(table_effect_est, "C:/Users/hp/Desktop/PhD_Oslo/Research/Parental_warmth/Results/Tables/table_effect_est")
  
  
# Examining Positivity
library(WeightIt)
library(cobalt)

bcs70_data_prop <- filter(bcs70_data_imp_raw, .imp == 10) %>% 
  mutate(warmth = factor(case_when(warmth >= 0.5 ~ 1,
                                   warmth < 0.5 ~ 0))) %>% 
  filter(!is.na(warmth))

prop_scores <- weightit(warmth ~ gender + migrant_background + children_household + chronic_condition + education + employment_status + social_class + living_situation + parental_smoking + parental_alcoholuse + smoking_adol + hyperactivity + behavioral_problems + emotional_problems,
                        data = bcs70_data_prop,
                        method = "glm",
                        stabilize = TRUE)

prop_score_plot <- bal.plot(prop_scores, 
                            var.name = "prop.score",
                            which = "both",
                            type = "density",
                                  alpha = 0.8) + 
                         labs(title = "British Cohort Study 1970",
                              x = "Propensity score") +
                          theme(plot.title = element_text(hjust = 0.5)) +
                          scale_fill_discrete(name = "Parental warmth")

ggsave(filename = "prop_score_plot.jpeg",
       path = "C:/Users/hp/Desktop/PhD_Oslo/Research/Parental_warmth/Results", 
       width = 8,
       height = 4,
       device = "jpeg",
       dpi=400)


