rm(list = ls())
# load libraries ------
library(tidyverse)
library(rstatix)
library(hausekeep)
library(lmerTest)
library(emmeans)
library(sjPlot)
library(InteractionPoweR)
library(pwr)
library(estimatr)
library(huxtable)
# Load data ----- 
list_desc = readRDS("./analysis/sp2-desc/out/1.2-2012_desc.rds")
df_sub_psfd_2012 = read_csv("./analysis/sp2-desc/out/1.2-2012_desc.csv")
vec_colnames = colnames(df_sub_psfd_2012)
emm_options(pbkrtest.limit = nrow(df_sub_psfd_2012) ,lmerTest.limit = nrow(df_sub_psfd_2012))

tab_summary = df_sub_psfd_2012 %>% summary() 
df_sub_psfd_2012 = df_sub_psfd_2012 %>% mutate(age_gp = as.factor(age_gp)) 

tib_cor_mat = read_rds("./analysis/sp3-stat_2012_cross_sec/out/2012_cor_mat.rds")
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

# Main effect ------
## Cognitive well-being ----
mod_life_eval = lmer(z_overall_life_eval ~ z_supp_pos + z_supp_neg + z_reap_gen + (1|id_house), df_sub_psfd_2012)
summaryh(mod_life_eval)
mod_regret = lmer(z_regret_comp ~ z_supp_pos + z_supp_neg + z_reap_gen + (1|id_house), df_sub_psfd_2012)
summaryh(mod_regret) 

## Emotional well-being ---
mod_emo_wb = lmer(z_emo_wb_comp ~ z_supp_pos + z_supp_neg + z_reap_gen +(1|id_house), df_sub_psfd_2012)
summaryh(mod_emo_wb)
## Physical health ----
mod_health = lmer(z_overall_health ~ z_supp_pos + z_supp_neg + z_reap_gen + (1|id_house), df_sub_psfd_2012)
summaryh(mod_health)
## Social resources ----
mod_emo_support = lmer(z_soc_emo_support_num ~ z_supp_pos + z_supp_neg + z_reap_gen + (1|id_house), df_sub_psfd_2012)
summaryh(mod_emo_support)
mod_ins_support = lmer(z_soc_ins_support_num ~ z_supp_pos + z_supp_neg + z_reap_gen + (1|id_house), df_sub_psfd_2012)
summaryh(mod_ins_support)
## Trsut ----
mod_trust_no_care = lmer(z_trust_no_care ~ z_supp_pos + z_supp_neg + z_reap_gen + (1|id_house), df_sub_psfd_2012)
summaryh(mod_trust_no_care)
mod_trust_taken_advan = lmer(z_trust_taken_advan ~ z_supp_pos + z_supp_neg + z_reap_gen + (1|id_house), df_sub_psfd_2012)
summaryh(mod_trust_taken_advan)

tab_reg = 
    huxreg(mod_life_eval, mod_emo_wb, mod_emo_support, mod_ins_support, mod_trust_no_care, mod_health, 
       statistics = c(N = "nobs"), 
       ci_level = .95,
       omit_coefs = c("(Intercept)", "sd__(Intercept)","sd__Observation"),
       number_format = "%.2f")
tab_reg[1, -1] = c("Life \nevaluation", "Emotional \nwell-being", "Emotional \nsupport", "Instrumental \nsupport", "Lack \nof support", "Physical \nhealth")
tab_reg$names[2] = "Suppression of positive emotions"
tab_reg$names[4] = "Suppression of negative emotions"
tab_reg$names[6] = "Pro-hedonic reappraisal"
tab_reg
tab_reg %>% write_rds("./analysis/sp3-stat_2012_cross_sec/out/tab_main_effects.rds")

tab_model(list(mod_life_eval, mod_regret, mod_emo_wb, mod_health, mod_emo_support, mod_ins_support, mod_trust_no_care, mod_trust_taken_advan), file = "./analysis/sp3-stat_2012_cross_sec/out/main_effect_no_reap.html")

# Moderation func ----
vec_z_ivs = c("z_supp_pos", "z_supp_neg")
vec_z_dvs = c("z_overall_life_eval", "z_regret_comp", 
        "z_emo_wb_comp", 
        "z_soc_emo_support_bin", "z_soc_ins_support_bin", 
         "z_trust_collab", "z_trust_no_care", "z_trust_taken_advan", 
        "z_overall_health", "z_health_compare", "health_affect_functioning")

func_mod = function(df, dv, ivs, mod){
    if (length(mod) > 1){
        mod = paste(mod, collapse = " * ")
    }
    str_formula_predictors = str_c(ivs, str_c(" * ", mod), collapse = " + ")
    str_formula = str_c(dv, " ~ ", str_formula_predictors, " + (1|id_house)")
    model = lmer(as.formula(str_formula), df)
    print("formula:")
    cat(str_formula, "\n")
    return(model)
    }

# Age moderation ----
list_desc$tib_age
df_sub_psfd_2012$age %>% hist()
df_sub_psfd_2012$age_gp %>% table

## Cognitive well-being ----
### Life evaluation ----
mod_age_life_eval = func_mod(df_sub_psfd_2012, "z_overall_life_eval", vec_z_ivs, "z_age")
summaryh(mod_age_life_eval)
test(emtrends(mod_age_life_eval, ~z_age, var = "z_supp_pos", at = list(z_age = c(-1,-.5, 0, .5, 1))))

### Regret ----
mod_age_regret = func_mod(df_sub_psfd_2012, "z_regret_comp", vec_z_ivs, "z_age")
summaryh(mod_age_regret)
#test(emtrends(mod_age_regret, ~z_age, var = "z_reap_comp", at = list(z_age = c(-1,-.5, 0, .5, 1))))

## Emotional well-being ----
mod_age_emo_wb = func_mod(df_sub_psfd_2012, "z_emo_wb_comp", vec_z_ivs, "z_age")
summaryh(mod_age_emo_wb)

## Physical health ----
mod_age_health = func_mod(df_sub_psfd_2012, "z_overall_health", vec_z_ivs, "z_age")
summaryh(mod_age_health)
test(emtrends(mod_age_health, ~z_age, var = "z_supp_pos", at = list(z_age = c(-1,-.5, 0, .5, 1))))

## Social resources ----
mod_age_soc_emo_support = func_mod(df_sub_psfd_2012 %>% filter(soc_emo_support_num < 50), "z_soc_emo_support_num", vec_z_ivs, "z_age") 
summaryh(mod_age_soc_emo_support)
mod_age_soc_ins_support = func_mod(df_sub_psfd_2012 %>% filter(soc_ins_support_num < 50), "z_soc_ins_support_num", vec_z_ivs, "z_age") 
summaryh(mod_age_soc_ins_support)

## Trust ---- 
mod_age_trust_no_care = func_mod(df_sub_psfd_2012, "z_trust_no_care", vec_z_ivs, "z_age") 
summaryh(mod_age_trust_no_care)
test(emtrends(mod_age_trust_no_care, ~z_age, var = "z_supp_pos", at = list(z_age = c(-1,-.5, 0, .5, 1))))
mod_age_trust_taken_advan = func_mod(df_sub_psfd_2012, "z_trust_taken_advan", vec_z_ivs, "z_age") 
summaryh(mod_age_trust_taken_advan)
test(emtrends(mod_age_trust_taken_advan, ~z_age, var = "z_supp_pos", at = list(z_age = c(-1,-.5, 0, .5, 1))))

tab_model(list(mod_age_life_eval, mod_age_regret, mod_age_emo_wb, mod_age_health, mod_age_soc_emo_support, mod_age_soc_ins_support, mod_age_trust_no_care, mod_age_trust_taken_advan), 
          file = "./analysis/sp3-stat_2012_cross_sec/out/mod_age_no_reap.html")

# SES moderation ----
## Subjectvie SES  -----
vec_ses_sub_lvl = (df_sub_psfd_2012$z_ses_sub %>% unique() %>% na.omit()) %>% sort()
### Cognitive well-being ----
mod_ses_sub_life_eval = func_mod(df_sub_psfd_2012, "z_overall_life_eval", vec_z_ivs, "z_ses_sub")
summaryh(mod_ses_sub_life_eval)
mod_ses_sub_regret = func_mod(df_sub_psfd_2012, "z_regret_comp", vec_z_ivs, "z_ses_sub") 
summaryh(mod_ses_sub_regret)
## Emotional well-being ----
mod_ses_sub_emo_wb = func_mod(df_sub_psfd_2012, "z_emo_wb_comp", vec_z_ivs, "z_ses_sub") 
summaryh(mod_ses_sub_emo_wb)
## Physical health ----
mod_ses_sub_health = func_mod(df_sub_psfd_2012, "z_overall_health", vec_z_ivs, "z_ses_sub")
summaryh(mod_ses_sub_health)
## Social resources ----
mod_ses_sub_emo_support = func_mod(df_sub_psfd_2012, "z_soc_emo_support_num", vec_z_ivs, "z_ses_sub") 
summaryh(mod_ses_sub_emo_support)
test(emtrends(mod_ses_sub_emo_support, ~z_ses_sub, var = "z_supp_pos", at = list(z_ses_sub = vec_ses_sub_lvl))) 
mod_ses_sub_ins_support = func_mod(df_sub_psfd_2012, "z_soc_ins_support_num", vec_z_ivs, "z_ses_sub")
summaryh(mod_ses_sub_ins_support)
## Trust ----
mod_ses_sub_trust_no_care = func_mod(df_sub_psfd_2012, "z_trust_no_care", vec_z_ivs, "z_ses_sub")
summaryh(mod_ses_sub_trust_no_care)
mod_ses_sub_trust_taken_advan = func_mod(df_sub_psfd_2012, "z_trust_taken_advan", vec_z_ivs, "z_ses_sub")
summaryh(mod_ses_sub_trust_taken_advan)
test(emtrends(mod_ses_sub_trust_taken_advan, ~z_ses_sub, var = "z_supp_pos", at = list(z_ses_sub = vec_ses_sub_lvl))) 
test(emtrends(mod_ses_sub_trust_taken_advan, ~z_ses_sub, var = "z_supp_neg", at = list(z_ses_sub = vec_ses_sub_lvl))) 

tab_model(list(mod_ses_sub_life_eval, mod_ses_sub_regret, mod_ses_sub_emo_wb, mod_ses_sub_health, mod_ses_sub_emo_support, mod_ses_sub_ins_support, mod_ses_sub_trust_no_care, mod_ses_sub_trust_taken_advan), 
          file = "./analysis/sp3-stat_2012_cross_sec/out/mod_ses_sub_no_reap.html")

## Salary range ----
### Cognitive well-being ----
mod_ses_sal_life_eval = func_mod(df_sub_psfd_2012 %>% filter(have_job == 1), "z_overall_life_eval", vec_z_ivs, "z_ses_salary_range") 
summaryh(mod_ses_sal_life_eval)
mod_ses_sal_regret = func_mod(df_sub_psfd_2012 %>% filter(have_job == 1), "z_regret_comp", vec_z_ivs, "z_ses_salary_range") 
summaryh(mod_ses_sal_regret)
### Emotional well-being ----
mod_ses_sal_emo_wb = func_mod(df_sub_psfd_2012 %>% filter(have_job == 1), "z_emo_wb_comp", vec_z_ivs, "z_ses_salary_range") 
summaryh(mod_ses_sal_emo_wb)
### Physical health ----
mod_ses_sal_health = func_mod(df_sub_psfd_2012 %>% filter(have_job == 1), "z_overall_health", vec_z_ivs, "z_ses_salary_range") 
summaryh(mod_ses_sal_health)
### Social resources ----
mod_ses_sal_emo_supp = func_mod(df_sub_psfd_2012 %>% filter(have_job == 1), "z_soc_emo_support_num", vec_z_ivs, "z_ses_salary_range") 
summaryh(mod_ses_sal_emo_supp)
mod_ses_sal_ins_supp = func_mod(df_sub_psfd_2012 %>% filter(have_job == 1), "z_soc_ins_support_num", vec_z_ivs, "z_ses_salary_range") 
summaryh(mod_ses_sal_ins_supp)
### Trust ----
mod_ses_sal_trust_no_care = func_mod(df_sub_psfd_2012 %>% filter(have_job == 1), "z_trust_no_care", vec_z_ivs, "z_ses_salary_range") 
summaryh(mod_ses_sal_trust_no_care)
#Think: This might be an antecedent of suppression, instead of the result thereof 
mod_ses_sal_trust_taken_advan = func_mod(df_sub_psfd_2012 %>% filter(have_job == 1), "z_trust_taken_advan", vec_z_ivs, "z_ses_salary_range") 
summaryh(mod_ses_sal_trust_taken_advan)
test(emtrends(mod_ses_sal_trust_taken_advan, ~z_ses_salary_range, var = "z_supp_pos", at = list(z_ses_salary_range = c(-1, 0, 1))))

tab_model(list(mod_ses_sal_life_eval, mod_ses_sal_regret, mod_ses_sal_emo_wb, mod_ses_sal_health, mod_ses_sal_emo_supp, mod_ses_sal_ins_supp, mod_ses_sal_trust_no_care, mod_ses_sal_trust_taken_advan), 
          file = "./analysis/sp3-stat_2012_cross_sec/out/mod_ses_sal_no_reap.html")

## Education ----
### Cognitive well-being ----
mod_ses_edu_life_eval = func_mod(df_sub_psfd_2012, "z_overall_life_eval", vec_z_ivs, "z_ses_edu")
summaryh(mod_ses_edu_life_eval)
test(emtrends(mod_ses_edu_life_eval, ~z_ses_edu, var = "z_supp_pos", at = list(z_ses_edu = c(-1, 0, 1))))
mod_ses_edu_regret = func_mod(df_sub_psfd_2012, "z_regret_comp", vec_z_ivs, "z_ses_edu") 
summaryh(mod_ses_edu_regret)
test(emtrends(mod_ses_edu_regret, ~z_ses_edu, var = "z_supp_pos", at = list(z_ses_edu = c(-1, 0, 1))))
test(emtrends(mod_ses_edu_regret, ~z_ses_edu, var = "z_supp_neg", at = list(z_ses_edu = c(-1, 0, 1))))

## Emotional well-being ----
mod_ses_edu_emo_wb = func_mod(df_sub_psfd_2012, "z_emo_wb_comp", vec_z_ivs, "z_ses_edu") 
summaryh(mod_ses_edu_emo_wb)
## Physical health ----
mod_ses_edu_health = func_mod(df_sub_psfd_2012, "z_overall_health", vec_z_ivs, "z_ses_edu") 
summaryh(mod_ses_edu_health)
#test(emtrends(mod_ses_edu_health, ~z_ses_edu, var = "z_supp_pos", at = list(z_ses_edu = c(-1, 0, 1))))

## Social resources ----
mod_ses_edu_emo_supp = func_mod(df_sub_psfd_2012, "z_soc_emo_support_num", vec_z_ivs, "z_ses_edu") 
summaryh(mod_ses_edu_emo_supp)
test(emtrends(mod_ses_edu_emo_supp, ~z_ses_edu, var = "z_supp_pos", at = list(z_ses_edu = c(-1, 0, 1))))

mod_ses_edu_ins_supp = func_mod(df_sub_psfd_2012, "z_soc_ins_support_num", vec_z_ivs, "z_ses_edu")
summaryh(mod_ses_edu_ins_supp)
test(emtrends(mod_ses_edu_ins_supp, ~z_ses_edu, var = "z_supp_pos", at = list(z_ses_edu = c(-1, 0, 1))))

## Trust ----
mod_ses_edu_trust_no_care = func_mod(df_sub_psfd_2012, "z_trust_no_care", vec_z_ivs, "z_ses_edu")
summaryh(mod_ses_edu_trust_no_care)
test(emtrends(mod_ses_edu_trust_no_care, ~z_ses_edu, var = "z_supp_pos", at = list(z_ses_edu = c(-1, 0, 1))))
test(emtrends(mod_ses_edu_trust_no_care, ~z_ses_edu, var = "z_supp_neg", at = list(z_ses_edu = c(-1, 0, 1))))

mod_ses_edu_trust_taken_advan = func_mod(df_sub_psfd_2012, "z_trust_taken_advan", vec_z_ivs, "z_ses_edu") 
summaryh(mod_ses_edu_trust_taken_advan)
test(emtrends(mod_ses_edu_trust_taken_advan, ~z_ses_edu, var = "z_supp_pos", at = list(z_ses_edu = c(-1, 0, 1))))

tab_model(list(mod_ses_edu_life_eval, mod_ses_edu_regret, mod_ses_edu_emo_wb, mod_ses_edu_health, mod_ses_edu_emo_supp, mod_ses_edu_ins_supp, mod_ses_edu_trust_no_care, mod_ses_edu_trust_taken_advan), 
         file = "./analysis/sp3-stat_2012_cross_sec/out/mod_ses_edu_no_reap.html")


# Gender moderation --------
## Cognitive well-being ------  
mod_gender_life_eval = func_mod(df_sub_psfd_2012, "z_overall_life_eval", vec_z_ivs, "gender")
summaryh(mod_gender_life_eval)

mod_gender_regret = func_mod(df_sub_psfd_2012, "z_regret_comp", vec_z_ivs, "gender")
summaryh(mod_gender_regret)

## Emotional well-being -------
mod_gender_emo_wb = func_mod(df_sub_psfd_2012, "z_emo_wb_comp", vec_z_ivs, "gender")
summaryh(mod_gender_emo_wb)

## Physical health ----
mod_gender_health = func_mod(df_sub_psfd_2012, "z_overall_health", vec_z_ivs, "gender")
summaryh(mod_gender_emo_wb)

## Social resources
mod_gender_emo_supp = func_mod(df_sub_psfd_2012, "z_soc_emo_support_num", vec_z_ivs, "gender") 
summaryh(mod_gender_emo_supp)

mod_gender_ins_supp = func_mod(df_sub_psfd_2012, "z_soc_ins_support_num", vec_z_ivs, "gender")
summaryh(mod_gender_ins_supp)

## Trust ----
mod_gender_trust_no_care = func_mod(df_sub_psfd_2012, "z_trust_no_care", vec_z_ivs, "gender")
summaryh(mod_gender_trust_no_care)
test(emtrends(mod_gender_trust_no_care, ~gender, var = "z_supp_pos", at = list(gender = c(0, 1))))

mod_gender_trust_taken_advan = func_mod(df_sub_psfd_2012, "z_trust_taken_advan", vec_z_ivs, "gender") 
summaryh(mod_gender_trust_taken_advan)

##############################
######## ---------- ##########  
##############################

# Intersectionality ------
##########
# To avoid model over-fit, for those without three-way interactions, 
# run two-way interaction models 
##########
## Age and sub SES ----
### Cognitive well-being ----
mod_age_ses_sub_life_eval = func_mod(df_sub_psfd_2012, "z_overall_life_eval", vec_z_ivs, c("z_age", "z_ses_sub")) 
summaryh(mod_age_ses_sub_life_eval)
df_sub_psfd_2012 %>% select(z_overall_life_eval, all_of(vec_z_ivs), "z_age", "z_ses_sub") %>% cor_mat() %>% cor_mark_significant()
#test(emtrends(mod_age_ses_sub_life_eval, ~ z_age*z_ses_sub, var = "z_reap_comp", at = list(z_age = c(-1, 0, 1), z_ses_sub = vec_ses_sub_lvl)))

mod_age_ses_sub_regret = func_mod(df_sub_psfd_2012, "z_regret_comp", vec_z_ivs, c("z_age", "z_ses_sub"))
summaryh(mod_age_ses_sub_regret)

## Emotional well-being ----
mod_age_ses_sub_emo_wb = func_mod(df_sub_psfd_2012, "z_emo_wb_comp", vec_z_ivs, c("z_age", "z_ses_sub"))
summaryh(mod_age_ses_sub_emo_wb) 

## Physical health ----
mod_age_ses_sub_health = func_mod(df_sub_psfd_2012, "z_overall_health", vec_z_ivs, c("z_age", "z_ses_sub"))
summaryh(mod_age_ses_sub_health)

## Social resources ----
mod_age_ses_sub_emo_supp = func_mod(df_sub_psfd_2012, "z_soc_emo_support_num", vec_z_ivs, c("z_age", "z_ses_sub"))
summaryh(mod_age_ses_sub_emo_supp)

mod_age_ses_sub_ins_supp = func_mod(df_sub_psfd_2012, "z_soc_ins_support_num", vec_z_ivs, c("z_age", "z_ses_sub"))
summaryh(mod_age_ses_sub_ins_supp)
test(emtrends(mod_age_ses_sub_ins_supp, ~ z_age*z_ses_sub, var = "z_supp_pos", at = list(z_age = c(-1, 0, 1), z_ses_sub = vec_ses_sub_lvl)))
test(emtrends(mod_age_ses_sub_ins_supp, ~ z_age*z_ses_sub, var = "z_supp_neg", at = list(z_age = c(-1, 0, 1), z_ses_sub = vec_ses_sub_lvl))) # To get contrast, add `pairwise` before "~"
## Trust ----
mod_age_ses_sub_trust_no_care = func_mod(df_sub_psfd_2012, "z_trust_no_care", vec_z_ivs, c("z_age", "z_ses_sub"))
summaryh(mod_age_ses_sub_trust_no_care)
test(emtrends(mod_age_ses_sub_trust_no_care, ~ z_age*z_ses_sub, var = "z_supp_pos", at = list(z_age = c(-1, 0, 1), z_ses_sub = vec_ses_sub_lvl)))

mod_age_ses_sub_trust_taken_advan = func_mod(df_sub_psfd_2012, "z_trust_taken_advan", vec_z_ivs, c("z_age", "z_ses_sub"))
summaryh(mod_age_ses_sub_trust_taken_advan)

tab_model(list(mod_age_ses_sub_life_eval, mod_age_ses_sub_regret, mod_age_ses_sub_emo_wb, mod_age_ses_sub_health, mod_age_ses_sub_emo_supp, mod_age_ses_sub_ins_supp, mod_age_ses_sub_trust_no_care, mod_age_ses_sub_trust_taken_advan), 
          file = "./analysis/sp3-stat_2012_cross_sec/out/mod_age_ses_sub_no_reap.html")

## Age and salary range ----
### Cognitive well-being ----
mod_age_ses_sal_life_eval = func_mod(df_sub_psfd_2012 %>% filter(have_job == 1), "z_overall_life_eval", vec_z_ivs, c("z_age", "z_ses_salary_range"))
summaryh(mod_age_ses_sal_life_eval)

mod_age_ses_sal_regret = func_mod(df_sub_psfd_2012 %>% filter(have_job == 1), "z_regret_comp", vec_z_ivs, c("z_age", "z_ses_salary_range"))
summaryh(mod_age_ses_sal_regret)

## Emotional well-being ----
mod_age_ses_sal_emo_wb = func_mod(df_sub_psfd_2012 %>% filter(have_job == 1), "z_emo_wb_comp", vec_z_ivs, c("z_age", "z_ses_salary_range"))
summaryh(mod_age_ses_sal_emo_wb)

## Physical health ----
mod_age_ses_sal_health = func_mod(df_sub_psfd_2012 %>% filter(have_job == 1), "z_overall_health", vec_z_ivs, c("z_age", "z_ses_salary_range"))
summaryh(mod_age_ses_sal_health)

## Social resources ----
mod_age_ses_sal_emo_supp = func_mod(df_sub_psfd_2012 %>% filter(have_job == 1), "z_soc_emo_support_num", vec_z_ivs, c("z_age", "z_ses_salary_range"))
summaryh(mod_age_ses_sal_emo_supp)

mod_age_ses_sal_ins_supp = func_mod(df_sub_psfd_2012 %>% filter(have_job == 1), "z_soc_ins_support_num", vec_z_ivs, c("z_age", "z_ses_salary_range"))
summaryh(mod_age_ses_sal_ins_supp)

## Trust ----
mod_age_ses_sal_trust_no_care = func_mod(df_sub_psfd_2012 %>% filter(have_job == 1), "z_trust_no_care", vec_z_ivs, c("z_age", "z_ses_salary_range"))
summaryh(mod_age_ses_sal_trust_no_care)

mod_age_ses_sal_trust_taken_advan = func_mod(df_sub_psfd_2012 %>% filter(have_job == 1), "z_trust_taken_advan", vec_z_ivs, c("z_age", "z_ses_salary_range"))
summaryh(mod_age_ses_sal_trust_taken_advan)

tab_model(list(mod_age_ses_sal_life_eval, mod_age_ses_sal_regret, mod_age_ses_sal_emo_wb, mod_age_ses_sal_health, mod_age_ses_sal_emo_supp, mod_age_ses_sal_ins_supp, mod_age_ses_sal_trust_no_care, mod_age_ses_sal_trust_taken_advan), 
          file = "./analysis/sp3-stat_2012_cross_sec/out/mod_age_ses_sal_no_reap.html")

## Age and education ----
### Cognitive well-being ----
mod_age_ses_edu_life_eval = func_mod(df_sub_psfd_2012, "z_overall_life_eval", vec_z_ivs, c("z_age", "z_ses_edu"))
summaryh(mod_age_ses_edu_life_eval)

mod_age_ses_edu_regret = func_mod(df_sub_psfd_2012, "z_regret_comp", vec_z_ivs, c("z_age", "z_ses_edu"))
summaryh(mod_age_ses_edu_regret)

## Emotional well-being -------
mod_age_ses_edu_emo_wb = func_mod(df_sub_psfd_2012, "z_emo_wb_comp", vec_z_ivs, c("z_age", "z_ses_edu"))
summaryh(mod_age_ses_edu_emo_wb)
test(emtrends(mod_age_ses_edu_emo_wb, ~ z_age*z_ses_edu, var = "z_supp_neg", at = list(z_age = c(-1, 0, 1), z_ses_edu = c(-1, 0, 1))))
test(emtrends(mod_age_ses_edu_emo_wb, ~ z_age*z_ses_edu, var = "z_reap_comp", at = list(z_age = c(-1, 0, 1), z_ses_edu = c(-1, 0, 1))))

## Physical health ----
mod_age_ses_edu_health = func_mod(df_sub_psfd_2012, "z_overall_health", vec_z_ivs, c("z_age", "z_ses_edu"))
summaryh(mod_age_ses_edu_health)

## Social resources ----
mod_age_ses_edu_emo_supp = func_mod(df_sub_psfd_2012, "z_soc_emo_support_num", vec_z_ivs, c("z_age", "z_ses_edu"))
summaryh(mod_age_ses_edu_emo_supp)

mod_age_ses_edu_ins_supp = func_mod(df_sub_psfd_2012, "z_soc_ins_support_num", vec_z_ivs, c("z_age", "z_ses_edu"))
summaryh(mod_age_ses_edu_ins_supp)

## Trust ----
mod_age_ses_edu_trust_no_care = func_mod(df_sub_psfd_2012, "z_trust_no_care", vec_z_ivs, c("z_age", "z_ses_edu"))
summaryh(mod_age_ses_edu_trust_no_care)

mod_age_ses_edu_trust_taken_advan = func_mod(df_sub_psfd_2012, "z_trust_taken_advan", vec_z_ivs, c("z_age", "z_ses_edu"))
summaryh(mod_age_ses_edu_trust_taken_advan)


tab_model(list(mod_age_ses_edu_life_eval, mod_age_ses_edu_regret, mod_age_ses_edu_emo_wb, mod_age_ses_edu_health, mod_age_ses_edu_emo_supp, mod_age_ses_edu_ins_supp, mod_age_ses_edu_trust_no_care, mod_age_ses_edu_trust_taken_advan), 
          file = "./analysis/sp3-stat_2012_cross_sec/out/mod_age_ses_edu_no_reap.html")

#### Table of models for each dv ----
# vec_mod_intersec = ls() %>% str_subset("mod_age_ses")# tab_model(vec_mod_intersec %>% str_subset("life") %>% lapply(get), file = "./analysis/sp3-stat/out/mod_intersec_life_eval.html") 
# tab_model(vec_mod_intersec %>% str_subset("regret") %>% lapply(get), file = "./analysis/sp3-stat/out/mod_intersec_regret.html")
# tab_model(vec_mod_intersec %>% str_subset("emo_wb") %>% lapply(get), file = "./analysis/sp3-stat/out/mod_emo_wb.html")
# tab_model(vec_mod_intersec %>% str_subset("health") %>% lapply(get), file = "./analysis/sp3-stat/out/mod_intersec_health.html")
# tab_model(vec_mod_intersec %>% str_subset("emo_supp") %>% lapply(get), file = "./analysis/sp3-stat/out/mod_interset_emo_support.html")
# tab_model(vec_mod_intersec %>% str_subset("ins_supp") %>% lapply(get), file = "./analysis/sp3-stat/out/mod_intersec_ins_support.html")
# tab_model(vec_mod_intersec %>% str_subset("trust_no") %>% lapply(get), file = "./analysis/sp3-stat/out/mod_intersec_trust_no_care.html")
# tab_model(vec_mod_intersec %>% str_subset("trust_taken") %>% lapply(get), file = "./analysis/sp3-stat/out/mod_intersec_trust_taken_advan.html")

# Post-hoc power consideration --------
all_mlm_n = c(nobs(mod_life_eval),nobs(mod_emo_wb), nobs(mod_health),
           nobs(mod_emo_support), nobs(mod_ins_support), 
           nobs(mod_trust_no_care), nobs(mod_trust_taken_advan))

vcov(mod_trust_no_care) %>% cov2cor()
-6.315012e-05/(0.01462953*0.01462953)
0.01462953
temp = summary(mod_trust_no_care)

vec_beta = seq(.01, .20, .0001)
vec_power = c()
for (beta in vec_beta){
    temp = pwrss::pwrss.t.reg(
       beta1 = beta, 
       alpha = .05, 
       alternative = "not equal",
       k = 3, r2 = 0.15,
       n = median(all_mlm_n) # 4931 
    )
    vec_power = c(vec_power, temp$power)
}

tibble(vec_beta, vec_power) %>% filter(vec_power <= .82) %>% print(n = Inf)
#plot(vec_beta, vec_power, type = "l", xlab = "Beta", ylab = "Power")

power_interaction_r2(
  alpha = 0.05,             # alpha, for the power analysis
  N = median(all_mlm_n),                  # sample size
  r.x1x2.y = 0.0368/2,           # interaction effect to test (correlation between x1*x2 and y)
  r.x1.y = .10,              # correlation between x1 and y
  r.x2.y = .10,              # correlation between x2 and y
  r.x1.x2 = .10,              # correlation between x1 and x2å
)

# Archive ----
df_psfd_wide %>% 
    select(contains("supp"), contains("reap"), contains("age"), contains("overall")) %>% 
    cor_mat() %>% 
    cor_mark_significant()

summaryh(lm(t1_overall_happy~t1_supp_neg+t1_supp_pos+t1_reap_upreg_pos+t1_reap_downreg_neg+t1_calm_down, df_psfd_wide))
summaryh(lm(t2_overall_happy~t1_supp_neg+t1_supp_pos+t1_reap_upreg_pos+t1_reap_downreg_neg+t1_overall_happy, df_psfd_wide))

df_psfd_wide %>% 
    select(contains("overall_happy"), contains("goodlife")) %>% 
    cor_mat() %>%   
    cor_mark_significant()

df_psfd_wide %>% colnames()

df_psfd_long %>% 
    group_by(wave) %>%
    summarise(across(contains("supp"), 
              list(mean = \(x) mean(x, na.rm = T),
                   sd = \(x) sd(x, na.rm = T))))

df_psfd_long %>% 
    anova_test(dv = supp_neg, wid = id_ind, within = wave, effect.size = "pes", detailed = T) 

df_psfd_long %>% select(wave, id_ind, supp_neg) %>% drop_na() %>%
    group_by(id_ind) %>% 
    filter(n() == 2) %>% ungroup() %>% 
    t_test(supp_neg~wave, paired = T, detailed = T) 

df_psfd_long %>% select(wave, id_ind, supp_pos) %>% drop_na() %>%
    group_by(id_ind) %>% 
    filter(n() == 2) %>% ungroup() %>% 
    t_test(supp_pos~wave, paired = T, detailed = T) 

df_psfd_long %>% select(wave, id_ind, supp_neg) %>% drop_na() %>%
    group_by(id_ind) %>% 
    filter(n() == 2) %>% 
    ggplot(aes(x = as.factor(wave), y = supp_neg)) +
    geom_point() + 
    geom_line(aes(group = id_ind), alpha = 0.2) 

# Test 
mod_test = lm(z_overall_life_eval ~ z_supp_pos*age_gp, df_sub_psfd_2012)
mod_test %>% summary
mod_test$
emtrends(mod_test, ~age_gp, var = "z_supp_pos", at = list(age_gp = levels(df_sub_psfd_2012$age_gp)))



df_sub_psfd_2012 %>% 
    group_by(age_gp) %>% 
    do(tidy(lm(z_overall_life_eval ~ z_supp_pos, data = .) )) %>% 
    filter(term == "z_supp_pos")
    
lm_mod_test = lm(z_overall_life_eval ~ z_supp_pos, df_sub_psfd_2012 %>% filter(age_gp == "25-35")) 
summary(lm_mod_test)
lm_mod_test$df.residual
dof = nrow(df_sub_psfd_2012 %>% select(z_supp_pos, z_overall_life_eval, age_gp) %>% drop_na()) - 8 # 7 predictors + 1 intercept
nominator = sum((lm_mod_test$residuals) ** 2, na.rm = T) / dof
xi = df_sub_psfd_2012 %>% filter(age_gp == "25-35") %>% pull(z_supp_pos) 
x_bar = mean(df_sub_psfd_2012 %>% filter(age_gp == "25-35") %>% pull(z_supp_pos), na.rm = T)
demoninator = sum((xi-x_bar)**2, na.rm = T)

sqrt(nominator/demoninator)

mod_test