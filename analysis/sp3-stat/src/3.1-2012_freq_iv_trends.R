# load libraries ------
library(tidyverse)
library(rstatix)
library(hausekeep)
library(lmerTest)
library(emmeans)

# Load data ----- 
list_desc = readRDS("./analysis/sp2-desc/out/1.2-2012_desc.rds")
df_sub_psfd_2012 = read_csv("./analysis/sp2-desc/out/1.2-2012_desc.csv")
vec_colnames = colnames(df_sub_psfd_2012)
emm_options(pbkrtest.limit = nrow(df_sub_psfd_2012) ,lmerTest.limit = nrow(df_sub_psfd_2012))

tab_summary = df_sub_psfd_2012 %>% summary() 
df_sub_psfd_2012 = 
    df_sub_psfd_2012 %>% 
    mutate(age_gp = as.factor(age_gp), 
           gender = as.factor(gender)) 

# Standardize ----
df_sub_psfd_2012 = 
    df_sub_psfd_2012 %>% 
    mutate(across(c(overall_life_eval, overall_health, health_compare, 
                    starts_with("emo_"), 
                    soc_emo_support_num, soc_ins_support_num, 
                    trust_taken_advan,trust_no_care,trust_collab,
                    starts_with("regret_"), 
                    contains("supp"), contains("reap"), 
                    age, 
                    contains("ses")), \(x) scale(x, scale = T) %>% as.numeric(), .names = "z_{.col}"))

# Age effect ----
cor_mat = 
    df_sub_psfd_2012 %>% 
    select(supp_pos, supp_neg, reap_comp, age, starts_with("ses"), overall_life_eval, emo_wb_comp) %>%
    cor_mat() %>% 
    cor_mark_significant()

cor_mat %>% huxtable::as_hux() %>% write_rds("./analysis/sp3-stat/out/2012_cor_mat.rds")

summaryh(lmer(z_supp_pos ~ z_age + I(z_age**2) + (1|id_house), df_sub_psfd_2012)) 
summaryh(lmer(z_supp_neg ~ z_age + I(z_age**2) + (1|id_house), df_sub_psfd_2012)) 
summaryh(lmer(z_reap_comp ~ z_age + I(z_age**2) + (1|id_house), df_sub_psfd_2012))

## Plot ----
df_plot =    
    df_sub_psfd_2012 %>% select(supp_pos, supp_neg, reap_comp, age, ses_sub, ses_edu, ses_salary_range, id_house) %>% 
    pivot_longer(cols = c(supp_pos, supp_neg, reap_comp), names_to = "Strategy", values_to = "value") %>%  
    mutate(Strategy = plyr::mapvalues(Strategy, from = c("supp_pos", "supp_neg", "reap_comp"), 
                              to = c("Suppression of positive emotions", "Suppression of negative emotions", "Reappraisal")))
plt_age_effect = 
    df_plot %>% 
    ggplot(aes(x = age, y = value, group = Strategy, color = Strategy)) +
    labs(x = "Age", y = "Value") +
    geom_smooth(method='lm', formula = y~poly(x, 2), size = 1.5) +
    scale_x_continuous(breaks = seq(25, 80, 5), limits = c(26, 78)) +
    scale_y_continuous(breaks = seq(1, 7, 1), limits = c(1, 7)) + 
    scale_color_manual(values = c("black", "purple", "salmon")) +
    theme_minimal() + 
    theme(
        axis.text = element_text(size = 12), 
        axis.title = element_text(size = 14),
        legend.position = "top",
        legend.title = element_text(size = 14),
        legend.text = element_text(size = 12)
    )

# SES 
## sub ses  
summaryh(lmer(z_supp_pos ~ z_ses_sub + I(z_ses_sub**2) + (1|id_house), df_sub_psfd_2012)) 
summaryh(lmer(z_supp_neg ~ z_ses_sub + I(z_ses_sub**2) + (1|id_house), df_sub_psfd_2012))
summaryh(lmer(z_reap_comp ~ z_ses_sub + I(z_ses_sub**2) + (1|id_house), df_sub_psfd_2012))

### plot
plt_sub_ses_effect = 
    df_plot %>% 
    ggplot(aes(x = ses_sub, y = value, group = Strategy, color = Strategy)) +
    labs(x = "Subjective SES", y = "Value") +
    geom_smooth(method='lm', formula = y~poly(x, 2), size = 1.5) +
    #scale_x_continuous(breaks = seq(25, 80, 5), limits = c(26, 78)) +
    scale_y_continuous(breaks = seq(1, 7, 1), limits = c(1, 7)) + 
    scale_color_manual(values = c("black", "purple", "salmon")) +
    theme_minimal() + 
    theme(
        axis.text = element_text(size = 12), 
        axis.title = element_text(size = 14),
        legend.position = "top",
        legend.title = element_text(size = 14),
        legend.text = element_text(size = 12)
    )


# edu
summaryh(lmer(z_supp_pos ~ z_ses_edu + I(z_ses_edu**2) + (1|id_house), df_sub_psfd_2012))
summaryh(lmer(z_supp_neg ~ z_ses_edu + I(z_ses_edu**2) + (1|id_house), df_sub_psfd_2012))
summaryh(lmer(z_reap_comp ~ z_ses_edu + I(z_ses_edu**2) + (1|id_house), df_sub_psfd_2012)) # quadratic effect 
df_sub_psfd_2012 %>% 
    ggplot(aes(x = ses_edu, y = reap_comp)) +
    geom_point() +
    stat_smooth(method='lm', formula = y~poly(x,2)) +
    theme_minimal()


plt_ses_edu = 
    df_plot %>% 
    ggplot(aes(x = ses_edu, y = value, group = Strategy, color = Strategy)) +
    labs(x = "Education", y = "Value") +
    geom_smooth(method='lm', formula = y~poly(x, 2), size = 1.5) +
    scale_x_continuous(breaks = seq(1, 15, 1), limits = c(1, 15)) +
    scale_y_continuous(breaks = seq(1, 7, 1), limits = c(1, 7)) + 
    scale_color_manual(values = c("black", "purple", "salmon")) +
    theme_minimal() + 
    theme(
        axis.text = element_text(size = 12), 
        axis.title = element_text(size = 14),
        legend.position = "top",
        legend.title = element_text(size = 14),
        legend.text = element_text(size = 12)
    )

# salary value
summaryh(lmer(z_supp_pos ~ z_ses_salary_range + I(z_ses_salary_range**2) + (1|id_house), df_sub_psfd_2012)) 
summaryh(lmer(z_supp_neg ~ z_ses_salary_range + I(z_ses_salary_range**2) + (1|id_house), df_sub_psfd_2012))
df_sub_psfd_2012 %>% 
    ggplot(aes(x = ses_salary_range, y = supp_neg)) +
    geom_point() +
    stat_smooth(method='lm', formula = y~poly(x,2)) +
    theme_minimal()
summaryh(lmer(z_reap_comp ~ z_ses_salary_range + I(z_ses_salary_range**2) + (1|id_house), df_sub_psfd_2012))
df_sub_psfd_2012 %>% 
    ggplot(aes(x = ses_salary_range, y = reap_comp)) +
    geom_point() +
    stat_smooth(method='lm', formula = y~poly(x,2)) +
    theme_minimal()

plt_ses_salary =
    df_plot %>% 
    ggplot(aes(x = ses_salary_range, y = value, group = Strategy, color = Strategy)) +
    labs(x = "Salary", y = "Value") +
    geom_smooth(method='lm', formula = y~poly(x, 2), size = 1.5) +
    scale_x_continuous(breaks = seq(0, 23, 1), limits = c(0, 23), expand = c(0, 1)) +
    scale_y_continuous(breaks = seq(1, 7, 1), limits = c(1, 7)) + 
    scale_color_manual(values = c("black", "purple", "salmon")) +
    theme_minimal() + 
    theme(
        axis.text = element_text(size = 12), 
        axis.title = element_text(size = 14),
        legend.position = "top",
        legend.title = element_text(size = 14),
        legend.text = element_text(size = 12)
    )


plt_age_effect
plt_sub_ses_effect  
plt_ses_edu
plt_ses_salary


# Intersection ------
# age + ses_sub
summaryh(lmer(z_supp_pos ~ z_age*z_ses_sub + (1|id_house), df_sub_psfd_2012)) 
summaryh(lmer(z_supp_neg ~ z_age*z_ses_sub + (1|id_house), df_sub_psfd_2012)) 
summaryh(lmer(z_reap_comp ~ z_age*z_ses_sub + (1|id_house), df_sub_psfd_2012))

# age + ses_edu
summaryh(lmer(z_supp_pos ~ z_age*z_ses_edu + (1|id_house), df_sub_psfd_2012))
summaryh(lmer(z_supp_neg ~ z_age*z_ses_edu + (1|id_house), df_sub_psfd_2012))
summaryh(lmer(z_reap_comp ~ z_age*z_ses_edu + (1|id_house), df_sub_psfd_2012))
 
# age + ses_salary
summaryh(lmer(z_supp_pos ~ z_age*z_ses_salary_range + (1|id_house), df_sub_psfd_2012)) 
summaryh(lmer(z_supp_neg ~ z_age*z_ses_salary_range + (1|id_house), df_sub_psfd_2012)) 
summaryh(lmer(z_reap_comp ~ z_age*z_ses_salary_range + (1|id_house), df_sub_psfd_2012)) 

# Archive ------ 

# Gender 
summaryh(lmer(z_supp_pos ~ z_ses_sub*gender+ (1|id_house), df_sub_psfd_2012))
summaryh(lmer(z_supp_neg ~ z_ses_sub*gender+ (1|id_house), df_sub_psfd_2012))
summaryh(lmer(z_reap_comp ~ z_ses_sub*gender+ (1|id_house), df_sub_psfd_2012))

summaryh(lmer(z_supp_pos ~ z_ses_salary_value*gender + (1|id_house), df_sub_psfd_2012))
reghelper::simple_slopes(lmer(z_supp_pos ~ z_ses_salary_value*gender + (1|id_house), df_sub_psfd_2012))
summaryh(lmer(z_supp_neg ~ z_ses_salary_value*gender + (1|id_house), df_sub_psfd_2012))
summaryh(lmer(z_reap_comp ~ z_ses_salary_value*gender + (1|id_house), df_sub_psfd_2012))
reghelper::simple_slopes(lmer(z_reap_comp ~ z_ses_salary_value*gender + (1|id_house), df_sub_psfd_2012))

summaryh(lmer(z_supp_pos ~ z_ses_edu*gender + (1|id_house), df_sub_psfd_2012))
reghelper::simple_slopes(lmer(z_supp_pos ~ z_ses_edu*gender + (1|id_house), df_sub_psfd_2012))
summaryh(lmer(z_supp_neg ~ z_ses_edu*gender + (1|id_house), df_sub_psfd_2012))
reghelper::simple_slopes(lmer(z_supp_neg ~ z_ses_edu*gender + (1|id_house), df_sub_psfd_2012))
summaryh(lmer(z_reap_comp ~ z_ses_edu*gender + (1|id_house), df_sub_psfd_2012))
reghelper::simple_slopes(lmer(z_reap_comp ~ z_ses_edu*gender + (1|id_house), df_sub_psfd_2012))

#summaryh(lmer(z_supp_pos ~ gender*z_age + (1|id_house), df_sub_psfd_2012))
#reghelper::simple_slopes(lmer(z_supp_pos ~ gender*z_age + (1|id_house), df_sub_psfd_2012))

summaryh(lmer(z_supp_pos ~ z_age*z_ses_sub + (1|id_house), df_sub_psfd_2012))
summaryh(lmer(z_supp_pos ~ z_age*z_ses_salary_value + (1|id_house), df_sub_psfd_2012))
summaryh(lmer(z_supp_pos ~ z_age*z_ses_edu + (1|id_house), df_sub_psfd_2012))

df_sub_psfd_2012 %>% 
    drop_na(age_gp) %>% 
    ggplot(aes(x = age_gp, y = supp_pos)) + 
    stat_summary(fun = mean, geom = "point") +
   # geom_smooth(method = "lm") + 
    labs(title = "Supportive positive", x = "Age", y = "Suppression of positve emotions")

