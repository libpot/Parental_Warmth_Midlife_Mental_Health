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


longi_models_conti <- warmth_linked_data_imp %>% 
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

longi_models_bin <- warmth_linked_data_imp %>% 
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


effect_est <- select(longi_models_conti, ends_with("_est")) %>% 
  bind_rows(., select(longi_models_bin, ends_with("_est"))) %>% 
  pivot_longer(cols = c(unadj_est, adj_est), names_to = "effect", values_to = "contrasts") %>% 
  group_by(effect, outcome) %>%  nest() %>% 
  mutate(contrasts = map(.x = data, ~ summary(pool(.x$contrasts), conf.int = TRUE))) %>% # pooling according to Rubin's rules
  select(contrasts) %>% unnest() %>% 
  select(effect, outcome, estimate, `2.5 %`, `97.5 %`) %>% 
  mutate(effect = ifelse(effect == "unadj_est", "unadjusted", "adjusted"),
    across(c(estimate, `2.5 %`, `97.5 %`), 
                  ~ ifelse(outcome == "smoking_5", .x * 100, .x))) 
write.csv(effect_est, "N:/durable/Data_analyses/Libor/Parental_Warmth/Results/Tables/effect_est")

table_effect_est <- effect_est %>% 
  mutate(across(c(estimate, `2.5 %`, `97.5 %`), 
                ~ formatC(round(.x, 2), format = "f", digits = 2)),
         estimate = paste0(estimate, " (", `2.5 %`, ", ", `97.5 %`, ")")) %>% 
  select(effect, outcome, estimate) %>% 
  pivot_wider(names_from = "effect",
              values_from = "estimate")
write.csv(table_effect_est, "N:/durable/Data_analyses/Libor/Parental_Warmth/Results/Tables/table_effect_est")



############################
### VISUALIZING RESULTS ###

effect_est <- read_csv("N:/durable/Data_analyses/Libor/Parental_Warmth/Results/Tables/effect_est") %>% 
mutate(across(c(estimate, `2.5 %`, `97.5 %`), 
              ~ ifelse(outcome == "selfesteem_5", -.x, .x)))

BCS_effect_est <- read_csv("N:/durable/Data_analyses/Libor/Parental_Warmth/Results/Tables/effect_est_mh16")[,-1]

plot_effect_estimates_YiN <- effect_est %>% 
  filter(outcome != "antidepressants", outcome != "anxiolytics") %>% 
  ungroup() %>% 
  mutate(outcome = factor(case_when(outcome == "depression_5" ~ "Depressive symptoms",
                                    outcome == "anxiety_5" ~ "Anxiety symptoms",
                                    outcome == "loneliness_5" ~ "Loneliness",
                                    outcome == "selfesteem_5" ~ "Self-esteem",
                                    outcome == "harmful_alcoholuse_5" ~ "Harmful alcohol use",
                                    outcome == "smoking_5" ~ "Smoking"),
                          levels = c("Smoking", "Harmful alcohol use", "Self-esteem", "Loneliness", "Anxiety symptoms", "Depressive symptoms"),
                          ordered = TRUE)) %>% 
arrange(outcome) %>% 
  ggplot(aes(x = estimate, y = outcome, color = effect, group = effect)) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "black") +
  geom_point(position = position_dodge(width = 0.5),
             size = 4) +
  geom_errorbar(aes(xmin = `2.5 %`,
                    xmax = `97.5 %`),
                position = position_dodge(width = 0.5),
                linewidth = 1,
                width = 0.5) +
  scale_color_manual(values = c("darkred", "orange")) + 
  theme_classic() +
  theme(legend.position = "right", 
        axis.text = element_text(size = 18, family = "Times"),
        axis.title.x = element_text(size = 18, family = "Times"),
        plot.title = element_text(size = 20, family = "Times", face = "bold", hjust = 0.5),
        #plot.subtitle = element_text(size = 20, family = "Times", hjust = 0.5, margin = margin(b = 20)),
        axis.ticks.y = element_blank(),
        axis.text.x = element_text(size = 18, family = "Times", color = "black"),
        axis.text.y = element_text(size = 18, family = "Times", color = "black"),
        legend.text = element_text(size = 18, family = "Times"),
        legend.title = element_text(size = 18, family = "Times")) +
  guides(color = guide_legend(reverse = TRUE)) +
  scale_x_continuous(breaks = c(-4,-3,-2,-1,0,1, 2,3), limits = c(-4.3, 3.2)) +
  labs(x = "Difference, 0 to 100 (95% CI)",
       y = "",
       title = "Young in Norway",
       #subtitle = "(1992 to 2020, 15 to 43 years)",
       color = "Estimation",
       group = "Estimation") 

plot_effect_estimates_BCS <- BCS_effect_est %>% 
  filter(effect != "adj_est_ext") %>% 
  ungroup() %>% 
  mutate(outcome = factor(case_when(outcome == "depression" ~ "Depressive symptoms",
                                    outcome == "anxiety" ~ "Anxiety symptoms",
                                    outcome == "life_satisfaction" ~ "Life satisfaction",
                                    outcome == "psychological_wellbeing" ~ "Psychological well-being",
                                    outcome == "harmful_alcohol_use" ~ "Harmful alcohol use",
                                    outcome == "smoking" ~ "Smoking"),
                          levels = c("Smoking", "Harmful alcohol use", "Psychological well-being", "Life satisfaction", "Anxiety symptoms", "Depressive symptoms"),
                          ordered = TRUE),
         effect = ifelse(effect == "unadj_est", "unadjusted", "adjusted")) %>% 
arrange(outcome) %>% 
  ggplot(aes(x = estimate, y = outcome, color = effect, group = effect)) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "black") +
  geom_point(position = position_dodge(width = 0.5),
             size = 4) +
  geom_errorbar(aes(xmin = `2.5 %`,
                    xmax = `97.5 %`),
                position = position_dodge(width = 0.5),
                linewidth = 1,
                width = 0.5) +
  scale_color_manual(values = c("darkred", "orange")) + 
  theme_classic() +
  theme(axis.text = element_text(size = 18, family = "Times"),
        plot.margin = margin(t = 5, r = 30, b = 5, l = 5),
        axis.title.x = element_text(size = 18, family = "Times"),
        plot.title = element_text(size = 20, family = "Times", face = "bold", hjust = 0.5),
        #plot.subtitle = element_text(size = 20, family = "Times", hjust = 0.5, margin = margin(b = 20)),
        axis.ticks.y = element_blank(),
        axis.text.x = element_text(size = 18, family = "Times", color = "black"),
        axis.text.y = element_text(size = 18, family = "Times", color = "black"),
        legend.position = "none") +
  guides(color = guide_legend(reverse = TRUE)) +
  scale_x_continuous(breaks = c(-4,-3,-2,-1,0,1,2,3), limits = c(-4.3, 3.2)) +
  labs(x = "Difference, 0 to 100 (95% CI)",
       y = "",
       title = "British Cohort Study 1970",
       #subtitle = "(1970 to 2016, 0 to 46 years)",
       color = "Estimation",
       group = "Estimation") 

plot_effect_est <- gridExtra::grid.arrange(plot_effect_estimates_BCS, 
                                           plot_effect_estimates_YiN, 
                                           ncol = 2, widths = c(1, 1.15))

ggsave(filename = "plot_effect_est.jpeg",
       plot_effect_est,
       path = "N:/durable/Data_analyses/Libor/Parental_Warmth/Results/Graphs", 
       width = 16,
       height = 8,
       device = "jpeg",
       dpi=400)


### EXAMINING POSITIVITY ###
library(cobalt)
library(WeightIt)

weighted_dataset_pos <- warmth_linked_data_imp_raw %>% 
  filter(.imp == 1) %>% 
  mutate(warmth_care = as.factor(case_when(warmth_care > 0.50 & warmth_care < 2  ~ 1,
                                           warmth_care < 0.50 & warmth_care > -1 ~ 0))) %>%
  filter(!is.na(warmth_care))


prop_scores <- weightit(warmth_care ~ baseline_age + gender + ethnicity + siblings + chronic_condition + parental_education + parental_employment + parental_occupation + living_situation + parental_smoking + parental_alcoholuse + anxiety_1 + depression_1 + selfesteem_1 + loneliness_1 + smoking_1 + harmful_alcoholuse_1, 
                        data = weighted_dataset_pos,
                        method = "glm", 
                        stabilize = TRUE)

prop_plot <- bal.plot(prop_scores, 
                      var.name = "prop.score",
                      type = "density",
                      which = "both",
                     alpha = 0.8) +
                           labs(title = paste0("Young in Norway"),
                                x = "Propensity score") +
                           theme(plot.title = element_text(hjust = 0.5)) +
                           scale_fill_discrete(name = "Parental Warmth")

ggsave(filename = "prop_plot.jpeg",
       path = "N:/durable/Data_analyses/Libor/Parental_Warmth/Results/Graphs", 
       width = 8, 
       height = 4,  
       bg="white",
       dpi=500)


##################################
### CAUSAL MEDIATION ANALYSIS ###
#################################

YiN_warmth_data <- read.csv("N:/durable/Data_analyses/Libor/Parental_Warmth/Data/YiN_warmth_data")
confounders_med <- c("baseline_age", "gender", "ethnicity", "siblings", "chronic_condition", "parental_education", "parental_employment", "parental_occupation", "living_situation", "parental_smoking", "parental_alcoholuse", "soc_connections_1", "anxiety_1", "depression_1", "selfesteem_1", "loneliness_1", "smoking_1", "harmful_alcoholuse_1")

# preparing the dataset
warmth_linked_data <- warmth_linked_data_raw %>% 
  mutate(across(c(baseline_age, warmth_care, parental_occupation, starts_with(c("depression", "anxiety", "loneliness", "selfesteem", "harmful_alcoholuse", "soc_connections", "smoking"))),
                as.numeric),
         across(c(gender, ethnicity, siblings, chronic_condition, parental_education, parental_employment, living_situation, parental_alcoholuse, parental_smoking, living_sit_t3, employment_t3, education_t3),
                as.factor)) %>% 
  pivot_longer(names_to = "outcome",
               values_to = "score",
               cols = c(anxiety_5, depression_5, loneliness_5, selfesteem_5, harmful_alcoholuse_5, smoking_5)) %>% 
  select(id, weights, 
         warmth_care,  
         baseline_age, gender, ethnicity, siblings, chronic_condition, 
         parental_education, parental_employment, parental_occupation, living_situation,
         starts_with("soc_connections"), living_sit_t3, employment_t3, education_t3,
         parental_smoking, parental_alcoholuse, 
         anxiety_1, depression_1, loneliness_1, selfesteem_1, harmful_alcoholuse_1, smoking_1,
         outcome, score)


CMA_models_lonely <- warmth_linked_data_imp %>% 
  filter(outcome == "loneliness_5") %>% 
  group_by(.imp, outcome) %>% 
  nest() %>%
  mutate(CMA = map(.x = data,
                   ~ cmest(data = .x, 
                           model = "gformula", 
                           outcome = "score", 
                           exposure = "warmth_care", 
                           mediator = "soc_connections_4", 
                           basec = confounders_med, 
                           EMint = TRUE, 
                           mreg = list("linear"), yreg = "linear", 
                           postc = c("living_sit_t3", "employment_t3", "education_t3"),
                           postcreg = list("logistic", "multinomial", "logistic"), 
                           astar = 0, a = 1, mval = list(0), 
                           estimation = "imputation", inference = "bootstrap", nboot = 1000)),
         PM_est = map(.x = CMA,
                      ~ summary(.x)$summarydf["rpm", ] %>% 
                        mutate(estimate = Estimate, `2.5 %` = `95% CIL`, `97.5 %` = `95% CIU`)))


CMA_models_paths <- CMA_models_lonely %>% 
  mutate(mreg = map(.x = CMA,
                    ~ summary(CMA_models_lonely$.x[[1]]$reg.output$mreg)$coefficients["warmth_care",]))

# manual pooling using Rubin's rules
pool_effect <- function(fits, effect) {
  Q <- map_dbl(fits, ~ .x$effect.pe[effect])
  U <- map_dbl(fits, ~ .x$effect.se[effect]^2)
  m <- length(Q)
  Q_bar <- mean(Q)
  U_bar <- mean(U)
  B <- var(Q)
  T_var <- U_bar + (1 + 1/m) * B
  df <- (m - 1) * (1 + U_bar / ((1 + 1/m) * B))^2
  tibble::tibble(effect = effect,
                 estimate = Q_bar,
                 se = sqrt(T_var),
                 df = df,
                 `2.5 %` = Q_bar - qt(0.975, df) * sqrt(T_var),
                 `97.5 %` = Q_bar + qt(0.975, df) * sqrt(T_var))}

pool_effect(CMA_models_lonely$CMA, "rpm")
pool_effect(CMA_models_lonely$CMA, "rtnie")
