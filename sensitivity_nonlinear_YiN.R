##################################################
### SENSITIVITY ANALYSIS: NON-LINEAR MODELLING ###
##################################################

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

UiN_data_weights <- read.csv("N:/durable/Data_analyses/Libor/Social_Gradient_Mental_Health_Lifespan/data/UiN_data_IPAW")
warmth_linked_data_imp_raw <- read.csv("N:/durable/Data_analyses/Libor/Parental_Warmth/Data/warmth_linked_data_imp") %>% 
  merge(., UiN_data_weights, by = "id")
warmth_linked_data_raw <- read.csv("N:/durable/Data_analyses/Libor/Parental_Warmth/Data/YiN_warmth_linked_data") %>% 
  merge(., UiN_data_weights, by = "id")


# adjustment set
confounders <- " + baseline_age + gender + ethnicity + siblings + chronic_condition + parental_education + parental_employment + parental_occupation + living_situation + parental_smoking + parental_alcoholuse + anxiety_1 + depression_1 + selfesteem_1 + loneliness_1 + smoking_1 + harmful_alcoholuse_1"

# preparing the dataset
warmth_linked_data_imp <- warmth_linked_data_imp_raw %>% 
  mutate(across(c(baseline_age, warmth_care, parental_occupation, starts_with(c("depression", "anxiety", "loneliness", "selfesteem", "harmful_alcoholuse", "soc_connections", "smoking")), antidepressants, anxiolytics),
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


longi_models_conti_nonlin <- warmth_linked_data_imp %>% 
  group_by(.imp, outcome) %>% 
  nest() %>% 
  filter(!(outcome == "smoking_5")) %>% 
  mutate(adj_model = map(.x = data,
                         ~ glm(as.formula(paste0("score ~ ", "ns(warmth_care, knots = quantile(warmth_care, probs = 0.50), Boundary.knots = quantile(warmth_care, probs = c(0.05, 0.95)))",
                                                 confounders)), family = "gaussian", data = .x, weights = .x$weights)),
         adj_est_p15 = map2(.x = adj_model,
                           .y = data,
                           ~ avg_comparisons(.x, variables = list(warmth_care = c(0,1.5)), vcov = "HC3", wts = .y$weights)),
         adj_est_p10 = map2(.x = adj_model,
                           .y = data,
                           ~ avg_comparisons(.x, variables = list(warmth_care = c(0,1)), vcov = "HC3", wts = .y$weights)),
         adj_est_p05 = map2(.x = adj_model,
                            .y = data,
                            ~ avg_comparisons(.x, variables = list(warmth_care = c(0,0.5)), vcov = "HC3", wts = .y$weights)),
         adj_est_m05 = map2(.x = adj_model,
                            .y = data,
                            ~ avg_comparisons(.x, variables = list(warmth_care = c(0,-0.5)), vcov = "HC3", wts = .y$weights)),
         adj_est_m10 = map2(.x = adj_model,
                           .y = data,
                           ~ avg_comparisons(.x, variables = list(warmth_care = c(0,-1)), vcov = "HC3", wts = .y$weights)),
         adj_est_m15 = map2(.x = adj_model,
                           .y = data,
                           ~ avg_comparisons(.x, variables = list(warmth_care = c(0,-1.5)), vcov = "HC3", wts = .y$weights)))


longi_models_bin_nonlin <- warmth_linked_data_imp %>% 
  group_by(.imp, outcome) %>% 
  nest() %>% 
  filter(outcome == "smoking_5") %>% 
  mutate(adj_model = map(.x = data,
                         ~ glm(as.formula(paste0("score ~ ", "ns(warmth_care, knots = quantile(warmth_care, probs = 0.50), Boundary.knots = quantile(warmth_care, probs = c(0.05, 0.95)))",
                                                 confounders)), binomial(link = "logit"), data = .x, weights = .x$weights)),
         adj_est_p15 = map2(.x = adj_model,
                            .y = data,
                            ~ avg_comparisons(.x, variables = list(warmth_care = c(0,1.5)), type = "response", vcov = "HC3", wts = .y$weights)),
         adj_est_p10 = map2(.x = adj_model,
                            .y = data,
                            ~ avg_comparisons(.x, variables = list(warmth_care = c(0,1)), type = "response", vcov = "HC3", wts = .y$weights)),
         adj_est_p05 = map2(.x = adj_model,
                            .y = data,
                            ~ avg_comparisons(.x, variables = list(warmth_care = c(0,0.5)), type = "response", vcov = "HC3", wts = .y$weights)),
         adj_est_m05 = map2(.x = adj_model,
                            .y = data,
                            ~ avg_comparisons(.x, variables = list(warmth_care = c(0,-0.5)), type = "response", vcov = "HC3", wts = .y$weights)),
         adj_est_m10 = map2(.x = adj_model,
                            .y = data,
                            ~ avg_comparisons(.x, variables = list(warmth_care = c(0,-1)), type = "response", vcov = "HC3", wts = .y$weights)),
         adj_est_m15 = map2(.x = adj_model,
                            .y = data,
                            ~ avg_comparisons(.x, variables = list(warmth_care = c(0,-1.5)), type = "response", vcov = "HC3", wts = .y$weights)))


effect_est_nonlin <- select(longi_models_conti_nonlin, starts_with("adj_est")) %>% 
  bind_rows(., select(longi_models_bin_nonlin, starts_with("adj_est"))) %>% 
  pivot_longer(cols = c(adj_est_p15:adj_est_m15), names_to = "effect", values_to = "contrasts") %>% 
  group_by(effect, outcome) %>%  nest() %>% 
  mutate(contrasts = map(.x = data, ~ summary(pool(.x$contrasts), conf.int = TRUE))) %>% # pooling according to Rubin's rules
  select(contrasts) %>% unnest() %>% 
  select(effect, outcome, contrast, estimate, `2.5 %`, `97.5 %`) %>% 
  mutate(across(c(estimate, `2.5 %`, `97.5 %`), 
                ~ ifelse(outcome == "smoking_5", .x * 100, .x)),
         across(c(estimate, `2.5 %`, `97.5 %`),
                ~ ifelse(contrast %in% c("0 - -0.5", "0 - -1", "0 - -1.5"), -.x, .x))) 
write.csv(effect_est_nonlin, "N:/durable/Data_analyses/Libor/Parental_Warmth/Results/Tables/effect_est_nonlin")


ref_eff <- data.frame(effect = "adj_est_0", outcome = unique(effect_est_nonlin$outcome), 
                      contrast = "0", estimate = 0, `2.5 %` = NA, `97.5 %` =  NA, check.names = FALSE)

plot_effect_nonlin_YiN <- effect_est_nonlin %>% 
  bind_rows(ref_eff) %>% 
  mutate(outcome = factor(case_when(outcome == "depression_5" ~ "Depressive symptoms",
                                    outcome == "anxiety_5" ~ "Anxiety symptoms",
                                    outcome == "loneliness_5" ~ "Loneliness",
                                    outcome == "selfesteem_5" ~ "Lack of self-esteem",
                                    outcome == "harmful_alcoholuse_5" ~ "Harmful alcohol use",
                                    outcome == "smoking_5" ~ "Smoking"),
                          levels = c("Depressive symptoms", "Anxiety symptoms", "Loneliness", "Lack of self-esteem", "Harmful alcohol use", "Smoking"),
                          ordered = TRUE),
         contrast = factor(case_when(contrast == "1.5 - 0" ~ "1.5",
                                     contrast == "1 - 0" ~ "1",
                                     contrast == "0.5 - 0" ~ "0.5",
                                     contrast == "0" ~ "0 \n(ref)",
                                     contrast == "0 - -0.5" ~ "-0.5",
                                     contrast == "0 - -1" ~ "-1",
                                     contrast == "0 - -1.5" ~ "-1.5"),
                           levels = c("-1.5", "-1", "-0.5", "0 \n(ref)", "0.5", "1", "1.5"),
                           ordered = TRUE)) %>% 
  arrange(outcome, contrast) %>% 
  ggplot(aes(x = contrast, y = estimate)) +
  #geom_hline(xintercept = 0, linetype = "dashed", color = "black") +
  geom_col(width = 0.3, colour = "darkred", fill = "darkred") +
  geom_errorbar(aes(ymin = `2.5 %`, ymax = `97.5 %`),
                 width = 0.15, linewidth = 0.5) +
  theme_classic() +
  geom_hline(yintercept = 0, linetype = "dashed", color = "black") +
  facet_wrap(~ outcome, ncol = 1) +
  #scale_x_continuous(breaks = c(-1.5, -1, -0.5, 0, 1, 0.5, 1.5)) +
  theme(axis.text = element_text(size = 18, family = "Times"),
        axis.title.y = element_text(size = 18, family = "Times"),
        axis.title.x = element_text(size = 18, family = "Times"),
        strip.text = element_text(size = 18, family = "Times"),
        plot.title = element_text(size = 20, family = "Times", face = "bold", hjust = 0.5),
        plot.subtitle = element_text(size = 20, family = "Times", hjust = 0.5, margin = margin(b = 20)),
        axis.ticks.y = element_blank(),
        axis.text.x = element_text(size = 18, family = "Times", color = "black", margin = margin(t = 10)),
        axis.text.y = element_text(size = 18, family = "Times", color = "black"),
        legend.text = element_text(size = 18, family = "Times"),
        legend.title = element_text(size = 18, family = "Times")) +
  guides(color = guide_legend(reverse = TRUE)) +
  labs(x = "Parental warmth (mean = 0, SD = 1)",
       y = "Adjusted difference, 0 to 100 (95% CI)",
       title = "Young in Norway",
       subtitle = "(1992 to 2020, 15 to 43 years)") 

ggsave(filename = "plot_effect_nonlin_YiN.jpeg",
       plot_effect_nonlin_YiN,
       path = "N:/durable/Data_analyses/Libor/Parental_Warmth/Results/Graphs", 
       width = 8,
       height = 12,
       device = "jpeg",
       dpi=400)
