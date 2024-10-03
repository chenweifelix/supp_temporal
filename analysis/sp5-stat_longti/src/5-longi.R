# load libraries ------
library(tidyverse)
library(rstatix)
library(hausekeep)
library(lmerTest)
library(emmeans)
library(sjPlot)
library(broom.mixed)
library(huxtable)
emm_options(pbkrtest.limit = 3610)
# Load data ----- 
list_desc = readRDS("./analysis/sp2-desc/out/1.2-2012_desc.rds")
df_sub_psfd_2012 = read_csv("./analysis/sp2-desc/out/1.2-2012_desc.csv")
vec_colnames_2012 = colnames(df_sub_psfd_2012)
df_sub_psfd_2014 = read_csv("./analysis/sp1-clean/out/psdf_sub_2014.csv")
vec_colnames_2014 = colnames(df_sub_psfd_2014)
df_sub_psfd_2016 = read_csv("./analysis/sp1-clean/out/psdf_sub_2016.csv")
vec_colnames_2016 = colnames(df_sub_psfd_2016)
df_sub_psfd_2018 = read_csv("./analysis/sp1-clean/out/psdf_sub_2018.csv")
vec_colnames_2018 = colnames(df_sub_psfd_2018)
df_sub_psfd_2020 = read_csv("./analysis/sp2-desc/out/1.2-2020_desc.csv")
vec_colnames_2020 = colnames(df_sub_psfd_2020)
df_sub_psfd_2022 = read_csv("./analysis/sp1-clean/out/psdf_sub_2022.csv")

# Wide formate -----
vec_dvs = c("overall_life_eval", "overall_health", "emo_wb_comp", "regret_comp", "trust_no_care")
vec_ivs = c("supp_pos", "supp_neg", "reap_comp")
df_sub_psfd_2012_small = df_sub_psfd_2012 %>% select(id_ind, id_house, all_of(vec_dvs), all_of(vec_ivs), soc_emo_support_num, soc_ins_support_num, gender, age, ses_sub, ses_salary_range, ses_edu) 
colnames(df_sub_psfd_2012_small)[3:17] = str_c("t12_", colnames(df_sub_psfd_2012_small)[3:17])
df_sub_psfd_2020_small = df_sub_psfd_2020 %>% select(id_ind, id_house, all_of(vec_dvs), all_of(vec_ivs))
colnames(df_sub_psfd_2020_small)[3:10] = str_c("t20_", colnames(df_sub_psfd_2020_small)[3:10])

colnames(df_sub_psfd_2014)[3:length(vec_colnames_2014)] = str_c("t14_", colnames(df_sub_psfd_2014)[3:length(vec_colnames_2014)])
colnames(df_sub_psfd_2016)[3:length(vec_colnames_2016)] = str_c("t16_", colnames(df_sub_psfd_2016)[3:length(vec_colnames_2016)])
colnames(df_sub_psfd_2018)[3:length(vec_colnames_2018)] = str_c("t18_", colnames(df_sub_psfd_2018)[3:length(vec_colnames_2018)])
colnames(df_sub_psfd_2022)[3:length(vec_colnames_2020)] = str_c("t22_", colnames(df_sub_psfd_2022)[3:length(vec_colnames_2020)])

df_sub_psfd_wide = 
    df_sub_psfd_2012_small %>% 
    left_join(df_sub_psfd_2014, by = c("id_ind", "id_house")) %>% 
    left_join(df_sub_psfd_2016, by = c("id_ind", "id_house")) %>% 
    left_join(df_sub_psfd_2018, by = c("id_ind", "id_house")) %>% 
    left_join(df_sub_psfd_2020_small, by = c("id_ind", "id_house")) %>% 
    left_join(df_sub_psfd_2022, by = c("id_ind", "id_house"))

df_sub_psfd_wide %>% select(contains("overall_life_eval")) %>% cor_mat() %>% cor_mark_significant()

df_sub_psfd_wide %>% write_csv("./analysis/sp5-stat_longti/out/psdf_sub_merge_2012_2020_wide.csv")

# Long format -----
df_sub_merge_long_1 = read_csv("./analysis/sp1-clean/out/psdf_sub_merge_2012_2020_long.csv")
df_sub_merge_long_2 = read_csv("./analysis/sp1-clean/out/psdf_sub_merge_other_years_long.csv")
df_sub_merge_long_2 = df_sub_merge_long_2 %>% filter(wave != "2022")
df_sub_merge_long = bind_rows(df_sub_merge_long_1, df_sub_merge_long_2)
vec_id_2012 = df_sub_merge_long %>% filter(wave == "2012") %>% pull(id_ind)
df_sub_merge_long = df_sub_merge_long %>% filter(id_ind %in% vec_id_2012) # only keep those who were collected in 2012


# Models -----
## Life evaluation -----
### Simple multiple regression -----
mod_life_eval_t12 = lmer(t12_overall_life_eval ~ t12_supp_pos + t12_supp_neg + t12_reap_comp + (1|id_house), data = df_sub_psfd_wide)
summaryh(mod_life_eval_t12)
mod_life_eval_t14 = lmer(t14_overall_life_eval ~ t12_supp_pos + t12_supp_neg + t12_reap_comp + (1|id_house), data = df_sub_psfd_wide)
summaryh(mod_life_eval_t14)
mod_life_eval_t16 = lmer(t16_overall_life_eval ~ t12_supp_pos + t12_supp_neg + t12_reap_comp + (1|id_house), data = df_sub_psfd_wide)
summaryh(mod_life_eval_t16)
mod_life_eval_t18 = lmer(t18_overall_life_eval ~ t12_supp_pos + t12_supp_neg + t12_reap_comp + (1|id_house), data = df_sub_psfd_wide)
summaryh(mod_life_eval_t18)
mod_life_eval_t20 = lmer(t20_overall_life_eval ~ t12_supp_pos + t12_supp_neg + t12_reap_comp + (1|id_house), data = df_sub_psfd_wide)
summaryh(mod_life_eval_t20)
mod_life_eval_t22 = lmer(t22_overall_life_eval ~ t12_supp_pos + t12_supp_neg + t12_reap_comp + (1|id_house), data = df_sub_psfd_wide)
summaryh(mod_life_eval_t22)

tab_reg_life_eval = 
    huxreg(mod_life_eval_t14, mod_life_eval_t16, mod_life_eval_t18, mod_life_eval_t20, 
       statistics = c(N = "nobs"), 
       ci_level = .95,
       omit_coefs = c("(Intercept)", "sd__(Intercept)","sd__Observation"),
       number_format = "%.2f")
tab_reg_life_eval[1, -1] = c("2014", "2016", "2018", "2020")
tab_reg_life_eval$names[2] = "Suppression of positive emotions (2012)"
tab_reg_life_eval$names[4] = "Suppression of negative emotions (2012)"
tab_reg_life_eval$names[6] = "Pro-hedonic reappraisal (2012)"
tab_reg_life_eval %>% write_rds("./analysis/sp5-stat_longti/out/tab_reg_life_eval.rds")


### Residuals -----
mod_resid_life_eval_14 = lmer(t14_overall_life_eval ~ t12_supp_pos + t12_supp_neg + t12_reap_comp + t12_overall_life_eval + (1|id_house), data = df_sub_psfd_wide)
summaryh(mod_resid_life_eval_14)
mod_resid_life_eval_16 = lmer(t16_overall_life_eval ~ t12_supp_pos + t12_supp_neg + t12_reap_comp + t14_overall_life_eval + t12_overall_life_eval + (1|id_house), data = df_sub_psfd_wide)
summaryh(mod_resid_life_eval_16)
mod_resid_life_eval_18 = lmer(t18_overall_life_eval ~ t12_supp_pos + t12_supp_neg + t12_reap_comp + t16_overall_life_eval + (1|id_house), data = df_sub_psfd_wide)
summaryh(mod_resid_life_eval_18)
mod_resid_life_eval_20 = lmer(t20_overall_life_eval ~ t12_supp_pos + t12_supp_neg + t12_reap_comp + t18_overall_life_eval + (1|id_house), data = df_sub_psfd_wide)
summaryh(mod_resid_life_eval_20)
mod_resid_life_eval_22 = lmer(t22_overall_life_eval ~ t12_supp_pos + t12_supp_neg + t12_reap_comp + t20_overall_life_eval + (1|id_house), data = df_sub_psfd_wide)
summaryh(mod_resid_life_eval_22)

## Health -----
### Simple multiple regression -----
mod_health_t12 = lmer(t12_overall_health ~ t12_supp_pos + t12_supp_neg + t12_reap_comp + (1|id_house), data = df_sub_psfd_wide)
summaryh(mod_health_t12)
mod_health_t14 = lmer(t14_overall_health ~ t12_supp_pos + t12_supp_neg + t12_reap_comp + (1|id_house), data = df_sub_psfd_wide)
summaryh(mod_health_t14)
mod_health_t16 = lmer(t16_overall_health ~ t12_supp_pos + t12_supp_neg + t12_reap_comp + (1|id_house), data = df_sub_psfd_wide)
summaryh(mod_health_t16)
mod_health_t18 = lmer(t18_overall_health ~ t12_supp_pos + t12_supp_neg + t12_reap_comp + (1|id_house), data = df_sub_psfd_wide)
summaryh(mod_health_t18)
mod_health_t20 = lmer(t20_overall_health ~ t12_supp_pos + t12_supp_neg + t12_reap_comp + (1|id_house), data = df_sub_psfd_wide)
summaryh(mod_health_t20)
mod_health_t22 = lmer(t22_overall_health ~ t12_supp_pos + t12_supp_neg + t12_reap_comp + (1|id_house), data = df_sub_psfd_wide)
summaryh(mod_health_t22)

tab_reg_health = 
    huxreg(mod_health_t14, mod_health_t16, mod_health_t18, mod_health_t20,
       statistics = c(N = "nobs"), 
       ci_level = .95,
       omit_coefs = c("(Intercept)", "sd__(Intercept)","sd__Observation"),
       number_format = "%.2f")
tab_reg_health[1, -1] = c("2014", "2016", "2018", "2020")
tab_reg_health$names[2] = "Suppression of positive emotions (2012)"
tab_reg_health$names[4] = "Suppression of negative emotions (2012)"
tab_reg_health$names[6] = "Pro-hedonic reappraisal (2012)"
tab_reg_health
tab_reg_health %>% write_rds("./analysis/sp5-stat_longti/out/tab_reg_health.rds")

### Residuals -----
mod_resid_health_14 = lmer(t14_overall_health ~ t12_supp_pos + t12_supp_neg + t12_reap_comp + t12_overall_health + (1|id_house), data = df_sub_psfd_wide)
summaryh(mod_resid_health_14)
mod_resid_health_16 = lmer(t16_overall_health ~ t12_supp_pos + t12_supp_neg + t12_reap_comp + t14_overall_health + t12_overall_health + (1|id_house), data = df_sub_psfd_wide)
summaryh(mod_resid_health_16)
mod_resid_health_18 = lmer(t18_overall_health ~ t12_supp_pos + t12_supp_neg + t12_reap_comp + t16_overall_health + (1|id_house), data = df_sub_psfd_wide)
summaryh(mod_resid_health_18)
mod_resid_health_20 = lmer(t20_overall_health ~ t12_supp_pos + t12_supp_neg + t12_reap_comp + t18_overall_health + (1|id_house), data = df_sub_psfd_wide)
summaryh(mod_resid_health_20)
mod_resid_health_22 = lmer(t22_overall_health ~ t12_supp_pos + t12_supp_neg + t12_reap_comp + t20_overall_health + (1|id_house), data = df_sub_psfd_wide)
summaryh(mod_resid_health_22)

## Emo_wb -----
### Simple multiple regression -----
mod_emo_wb_t12 = lmer(t12_emo_wb_comp ~ t12_supp_pos + t12_supp_neg + t12_reap_comp + (1|id_house), data = df_sub_psfd_wide)
summaryh(mod_emo_wb_t12)
mod_emo_wb_t16 = lmer(t16_emo_wb_comp ~ t12_supp_pos + t12_supp_neg + t12_reap_comp + (1|id_house), data = df_sub_psfd_wide)
summaryh(mod_emo_wb_t16)
mod_emo_wb_t20 = lmer(t20_emo_wb_comp ~ t12_supp_pos + t12_supp_neg + t12_reap_comp + (1|id_house), data = df_sub_psfd_wide)
summaryh(mod_emo_wb_t20)
mod_emo_wb_t22 = lmer(t22_emo_wb_comp ~ t12_supp_pos + t12_supp_neg + t12_reap_comp + (1|id_house), data = df_sub_psfd_wide)
summaryh(mod_emo_wb_t22)

tab_reg_emo_wb = 
    huxreg(mod_emo_wb_t16, mod_emo_wb_t20,
       statistics = c(N = "nobs"), 
       ci_level = .95,
       omit_coefs = c("(Intercept)", "sd__(Intercept)","sd__Observation"),
       number_format = "%.2f")
tab_reg_emo_wb[1, -1] = c("2016", "2020")
tab_reg_emo_wb$names[2] = "Suppression of positive emotions (2012)"
tab_reg_emo_wb$names[4] = "Suppression of negative emotions (2012)"
tab_reg_emo_wb$names[6] = "Pro-hedonic reappraisal (2012)"
tab_reg_emo_wb
tab_reg_emo_wb %>% write_rds("./analysis/sp5-stat_longti/out/tab_reg_emo_wb.rds")

### Residuals -----
mod_resid_emo_wb_16 = lmer(t16_emo_wb_comp ~ t12_supp_pos + t12_supp_neg + t12_reap_comp + t12_emo_wb_comp + (1|id_house), data = df_sub_psfd_wide)
summaryh(mod_resid_emo_wb_16)
mod_resid_emo_wb_20 = lmer(t20_emo_wb_comp ~ t12_supp_pos + t12_supp_neg + t12_reap_comp + t16_emo_wb_comp + (1|id_house), data = df_sub_psfd_wide)
summaryh(mod_resid_emo_wb_20)
mod_resid_emo_wb_22 = lmer(t22_emo_wb_comp ~ t12_supp_pos + t12_supp_neg + t12_reap_comp + t20_emo_wb_comp + (1|id_house), data = df_sub_psfd_wide)
summaryh(mod_resid_emo_wb_22)

## Emotional Support -----
### Simple multiple regression -----
mod_emo_supp_t12 = lmer(t12_soc_emo_support_num ~ t12_supp_pos + t12_supp_neg + t12_reap_comp + (1|id_house), data = df_sub_psfd_wide)
summaryh(mod_emo_supp_t12)
mod_emo_supp_t18 = lmer(t18_soc_emo_support_num ~ t12_supp_pos + t12_supp_neg + t12_reap_comp + (1|id_house), data = df_sub_psfd_wide)
summaryh(mod_emo_supp_t18)

### Residuals -----
mod_resid_emo_supp_18 = lmer(t18_soc_emo_support_num ~ t12_supp_pos + t12_supp_neg + t12_reap_comp + t12_soc_emo_support_num + (1|id_house), data = df_sub_psfd_wide)
summaryh(mod_resid_emo_supp_18)

## Instrumental Support -----
### Simple multiple regression -----
mod_ins_supp_t12 = lmer(t12_soc_ins_support_num ~ t12_supp_pos + t12_supp_neg + t12_reap_comp + (1|id_house), data = df_sub_psfd_wide)
summaryh(mod_ins_supp_t12)
mod_ins_supp_t18 = lmer(t18_soc_ins_support_num ~ t12_supp_pos + t12_supp_neg + t12_reap_comp + (1|id_house), data = df_sub_psfd_wide)
summaryh(mod_ins_supp_t18)

### Residuals -----
mod_resid_ins_supp_18 = lmer(t18_soc_ins_support_num ~ t12_supp_pos + t12_supp_neg + t12_reap_comp + t12_soc_ins_support_num + (1|id_house), data = df_sub_psfd_wide)
summaryh(mod_resid_ins_supp_18)

# Desc stats -----

df_sub_psfd_2012 %>% summarise(mean_life_eval = mean(overall_life_eval, na.rm = T), sd_life_eval = sd(overall_life_eval, na.rm = T))
df_sub_psfd_2014 %>% summarise(mean_life_eval = mean(overall_life_eval, na.rm = T), sd_life_eval = sd(overall_life_eval, na.rm = T))
df_sub_psfd_2016 %>% summarise(mean_life_eval = mean(overall_life_eval, na.rm = T), sd_life_eval = sd(overall_life_eval, na.rm = T))
df_sub_psfd_2018 %>% summarise(mean_life_eval = mean(overall_life_eval, na.rm = T), sd_life_eval = sd(overall_life_eval, na.rm = T))
df_sub_psfd_2020 %>% summarise(mean_life_eval = mean(overall_life_eval, na.rm = T), sd_life_eval = sd(overall_life_eval, na.rm = T))
df_sub_psfd_2022 %>% summarise(mean_life_eval = mean(overall_life_eval, na.rm = T), sd_life_eval = sd(overall_life_eval, na.rm = T))