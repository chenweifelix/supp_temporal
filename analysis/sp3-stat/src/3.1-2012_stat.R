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
df_sub_psfd_2012 = df_sub_psfd_2012 %>% mutate(age_gp = as.factor(age_gp)) 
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
summaryh(lmer(z_overall_life_eval ~ z_supp_pos + z_supp_neg + z_reap_comp + (1|id_house), df_sub_psfd_2012))
summaryh(lmer(z_regret_comp ~ z_supp_pos + z_supp_neg + z_reap_comp + (1|id_house), df_sub_psfd_2012))
## Emotional well-being ---
summaryh(lmer(z_emo_wb_comp ~ z_supp_pos + z_supp_neg + z_reap_comp + (1|id_house), df_sub_psfd_2012))
## Social resources ----
summaryh(lmer(z_soc_emo_support_bin ~ z_supp_pos + z_supp_neg + z_reap_comp + (1|id_house), df_sub_psfd_2012))
summaryh(lmer(z_soc_ins_support_bin ~ z_supp_pos + z_supp_neg + z_reap_comp + (1|id_house), df_sub_psfd_2012))

summaryh(lmer(z_trust_collab ~ z_supp_pos + z_supp_neg + z_reap_comp + (1|id_house), df_sub_psfd_2012))
summaryh(lmer(z_trust_no_care ~ z_supp_pos + z_supp_neg + z_reap_comp + (1|id_house), df_sub_psfd_2012))
summaryh(lmer(z_trust_taken_advan ~ z_supp_pos + z_supp_neg + z_reap_comp + (1|id_house), df_sub_psfd_2012))

## Physical health ----
summaryh(lmer(z_overall_health ~ z_supp_pos + z_supp_neg + z_reap_comp + (1|id_house), df_sub_psfd_2012))
summaryh(lmer(z_health_compare ~ z_supp_pos + z_supp_neg + z_reap_comp + (1|id_house), df_sub_psfd_2012))
summaryh(lmer(health_affect_functioning ~ z_supp_pos + z_supp_neg + z_reap_comp + (1|id_house), df_sub_psfd_2012))

# Moderation func ----
vec_z_ivs = c("z_supp_pos", "z_supp_neg", "z_reap_comp")
str_z_mod = "z_age"
vec_z_dvs = c("z_overall_life_eval", "z_regret_comp", 
        "z_emo_wb_comp", 
        "z_soc_emo_support_bin", "z_soc_ins_support_bin", 
         "z_trust_collab", "z_trust_no_care", "z_trust_taken_advan", 
        "z_overall_health", "z_health_compare", "health_affect_functioning")

func_mod = function(df, dv, ivs, mod){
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
func_mod(df_sub_psfd_2012, "z_overall_life_eval", vec_z_ivs, str_z_mod) %>% summaryh()
summaryh(mod_life_eval_age_num)
# Main eff: 
## supp of pos; Reap
# Interaction: 
## reap*age
emtrends(mod_life_eval_age_num, ~z_age, var = "z_reap_comp", at = list(z_age = c(-1,-.5, 0, .5, 1)))
# Less and less effective with age
mod_life_eval_age_gp = func_mod(df_sub_psfd_2012, "z_overall_life_eval", vec_z_ivs, "age_gp")
emtrends(mod_life_eval_age_gp, ~age_gp, var = "z_reap_comp", at = list(age_gp = levels(df_sub_psfd_2012$age_gp)))
# Most effective in younger and mid-yong age groups, rebound in older age group

### Regret ----
mod_regret_age_num = func_mod(df_sub_psfd_2012, "z_regret_comp", vec_z_ivs, "z_age")
summaryh(mod_regret_age_num)
emtrends(mod_regret_age_num, ~z_age, var = "z_reap_comp", at = list(z_age = c(-1,-.5, 0, .5, 1)))
mod_regret_age_gp = func_mod(df_sub_psfd_2012, "z_regret_comp", vec_z_ivs, "age_gp")
emtrends(mod_regret_age_gp, ~age_gp, var = "z_reap_comp", at = list(age_gp = levels(df_sub_psfd_2012$age_gp)))

## Emotional well-being ----
mod_emo_wb_age_num = func_mod(df_sub_psfd_2012, "z_emo_wb_comp", vec_z_ivs, "z_age")
summaryh(mod_emo_wb_age_num)

## Social resources ----
### Emotional support ----
df_sub_psfd_2012$soc_emo_support_bin %>% table
mod_soc_emo_support_age_num = glmer(soc_emo_support_bin~z_reap_comp*z_age + z_supp_pos*z_age + z_supp_neg*z_age  + (1|id_house), df_sub_psfd_2012, family = binomial, control = glmerControl(optimizer = "bobyqa")) 
summaryh(mod_soc_emo_support_age_num)
emtrends(mod_soc_emo_support_age_num, ~z_age, var = "z_supp_pos", at = list(z_age = c(-1,-.5, 0, .5, 1)))
emtrends(mod_soc_emo_support_age_num, ~z_age, var = "z_reap_comp", at = list(z_age = c(-1,-.5, 0, .5, 1)))
reghelper::simple_slopes(mod_soc_emo_support_age_num)

df_sub_psfd_2012$soc_ins_support_bin %>% table
mod_soc_ins_support_age_num = glmer(soc_ins_support_bin~z_supp_pos*z_age + z_supp_neg*z_age + z_reap_comp*z_age + (1|id_house), df_sub_psfd_2012, family = poisson, control = glmerControl(optimizer = "bobyqa")) 
# Convergence issue
df_temp = df_sub_psfd_2012 %>% group_by(id_house) %>% filter(row_number() == 1) %>% ungroup()
df_temp$age_gp %>% table
mod_soc_ins_support_age_num = glm(soc_ins_support_bin~z_supp_pos*z_age + z_supp_neg*z_age + z_reap_comp*z_age, df_temp, family = binomial) 
summaryh(mod_soc_ins_support_age_num)
emtrends(mod_soc_ins_support_age_num, ~z_age, var = "z_supp_pos", at = list(z_age = c(-1,-.5, 0, .5, 1)))
##

summaryh(lmer(z_trust_no_care ~ z_supp_pos*z_age + z_supp_neg*z_age + z_reap_comp*z_age + (1|id_house), df_sub_psfd_2012))
summaryh(lmer(z_trust_taken_advan ~ z_supp_pos*z_age + z_supp_neg*z_age + z_reap_comp*z_age + (1|id_house), df_sub_psfd_2012))
summaryh(lmer(z_overall_health ~ z_supp_pos*z_age + z_supp_neg*z_age + z_reap_comp*z_age + (1|id_house), df_sub_psfd_2012))
summaryh(lmer(z_health_compare ~ z_supp_pos*z_age + z_supp_neg*z_age + z_reap_comp*z_age + (1|id_house), df_sub_psfd_2012))


summaryh(mod_ses_mod)

 #SES moderation ----
lmer(z_overall_life_eval ~ z_supp_pos*z_ses_salary_range + z_supp_neg*z_ses_salary_range + z_reap_comp*z_ses_salary_range + (1|id_house), df_sub_psfd_2012)
lmer(z_overall_life_eval ~ z_supp_pos*z_ses_sub + z_supp_neg*z_ses_sub + z_reap_comp*z_ses_sub + (1|id_house), df_sub_psfd_2012)
lmer(z_overall_life_eval ~ z_supp_pos*z_ses_edu + z_supp_neg*z_ses_edu + z_reap_comp*z_ses_edu + (1|id_house), df_sub_psfd_2012)





reghelper::simple_slopes(mod_ses_mod)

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