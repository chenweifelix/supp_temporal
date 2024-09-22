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

# SES 
## sub ses  
summaryh(lmer(z_supp_pos ~ z_ses_sub + I(z_ses_sub**2) + (1|id_house), df_sub_psfd_2012)) 
summaryh(lmer(z_supp_neg ~ z_ses_sub + I(z_ses_sub**2) + (1|id_house), df_sub_psfd_2012))
summaryh(lmer(z_reap_comp ~ z_ses_sub + I(z_ses_sub**2) + (1|id_house), df_sub_psfd_2012))

# edu
summaryh(lmer(z_supp_pos ~ z_ses_edu + I(z_ses_edu**2) + (1|id_house), df_sub_psfd_2012))
summaryh(lmer(z_supp_neg ~ z_ses_edu + I(z_ses_edu**2) + (1|id_house), df_sub_psfd_2012))
summaryh(lmer(z_reap_comp ~ z_ses_edu + I(z_ses_edu**2) + (1|id_house), df_sub_psfd_2012)) # quadratic effect 
df_sub_psfd_2012 %>% 
    ggplot(aes(x = ses_edu, y = reap_comp)) +
    geom_point() +
    stat_smooth(method='lm', formula = y~poly(x,2)) +
    theme_minimal()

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

