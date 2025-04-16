# load libraries ------
library(tidyverse)
library(rstatix)
library(hausekeep)
library(lmerTest)
library(emmeans)
library(sjPlot)
library(broom.mixed)
library(huxtable)
library(latex2exp)
library(ggsci)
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
df_sub_psfd_2020_small = df_sub_psfd_2020 %>% select(id_ind, id_house, all_of(vec_dvs), all_of(vec_ivs), ses_salary_range)
colnames(df_sub_psfd_2020_small)[3:11] = str_c("t20_", colnames(df_sub_psfd_2020_small)[3:11])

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

df_sub_psfd_wide %>% select(contains("emo_wb")) %>% cor_mat() %>% cor_mark_significant()
df_sub_psfd_wide %>% select(t18_soc_emo_support_num, t18_soc_ins_support_num) %>% cor_test()

df_sub_psfd_wide %>% 
    select(t12_reap_comp, t12_supp_pos, t12_supp_neg,
            t20_reap_comp, t20_supp_pos, t20_supp_neg) %>% 
    cor_mat() %>% 
    cor_mark_significant()

df_sub_psfd_wide %>% select(t20_reap_comp, t20_supp_pos, t20_supp_neg) %>% 
    summarize(across(everything(), \(x) sum(!is.na(x)))) 

df_sub_psfd_wide %>% 
    select(contains("range")) %>% 
    summarize(across(everything(), \(x) sd(x, na.rm = T)))

df_sub_psfd_wide %>% 
    select(t12_reap_comp, t12_supp_pos, t12_supp_neg, contains("range")) %>% 
    cor_mat() %>%
    cor_mark_significant()

df_sub_psfd_wide = df_sub_psfd_wide %>% mutate(income_mean = rowMeans(select(., contains("salary_range")), na.rm = TRUE)) 

df_sub_psfd_wide = df_sub_psfd_wide %>% mutate(across(3:last_col(), ~ scale(.x, scale = T) %>% as.numeric(), .names = "z_{.col}")) 

df_sub_psfd_wide %>% write_csv("./analysis/sp5-stat_longti/out/psdf_sub_merge_2012_2020_wide.csv")

# Long format -----
df_sub_merge_long_1 = read_csv("./analysis/sp1-clean/out/psdf_sub_merge_2012_2020_long.csv")
df_sub_merge_long_2 = read_csv("./analysis/sp1-clean/out/psdf_sub_merge_other_years_long.csv")
df_sub_merge_long_2 = df_sub_merge_long_2 %>% filter(wave != "2022")
df_sub_merge_long = bind_rows(df_sub_merge_long_1, df_sub_merge_long_2)
#unique(df_sub_merge_long$wave) 
#write_csv(df_sub_merge_long, "./analysis/sp5-stat_longti/out/psdf_sub_merge_2012_2020_long.csv")
vec_id_2012 = df_sub_merge_long %>% filter(wave == "2012") %>% pull(id_ind)
df_sub_merge_long = df_sub_merge_long %>% filter(id_ind %in% vec_id_2012) # only keep those who were collected in 2012


# Sample characteristics ------
desc_stat = 
    df_sub_merge_long %>% 
    group_by(wave) %>% 
    summarize(n_id_house = n_distinct(id_house), n_id_ind = n_distinct(id_ind), 
              mean_age = mean(age, na.rm = T), sd_age = sd(age, na.rm = T), min_age = min(age, na.rm = T), max_age = max(age, na.rm = T))

df_sub_merge_long %>% filter(wave == 2012) %>% pull(gender) %>% table %>% prop.table()

att_rate_ind_2014 = round(1 - (desc_stat[[2, "n_id_ind"]] / desc_stat[[1, "n_id_ind"]]), 4)
att_rate_house_2014 = round(1 - (desc_stat[[2, "n_id_house"]] / desc_stat[[1, "n_id_house"]]), 4)

att_rate_ind_2016 = round(1 - (desc_stat[[3, "n_id_ind"]] / desc_stat[[2, "n_id_ind"]]), 4)
att_rate_house_2016 = round(1 - (desc_stat[[3, "n_id_house"]] / desc_stat[[2, "n_id_house"]]), 4)

att_rate_ind_2018 = round(1 - (desc_stat[[4, "n_id_ind"]] / desc_stat[[3, "n_id_ind"]]), 4)
att_rate_house_2018 = round(1 - (desc_stat[[4, "n_id_house"]] / desc_stat[[3, "n_id_house"]]), 4)

att_rate_ind_2020 = round(1 - (desc_stat[[5, "n_id_ind"]] / desc_stat[[4, "n_id_ind"]]), 4)
att_rate_house_2020 = round(1 - (desc_stat[[5, "n_id_house"]] / desc_stat[[4, "n_id_house"]]), 4)

mean(att_rate_ind_2014, att_rate_ind_2016, att_rate_ind_2018, att_rate_ind_2020)
mean(att_rate_house_2014, att_rate_house_2016, att_rate_house_2018, att_rate_house_2020)

# Models -----
## Life evaluation -----
### Simple multiple regression -----
mod_life_eval_t12 = lmer(z_t12_overall_life_eval ~ z_t12_supp_pos + z_t12_supp_neg + z_t12_reap_comp + (1|id_house), data = df_sub_psfd_wide)
summaryh(mod_life_eval_t12)
mod_life_eval_t14 = lmer(z_t14_overall_life_eval ~ z_t12_supp_pos + z_t12_supp_neg + z_t12_reap_comp + (1|id_house), data = df_sub_psfd_wide)
summaryh(mod_life_eval_t14)
mod_life_eval_t16 = lmer(z_t16_overall_life_eval ~ z_t12_supp_pos + z_t12_supp_neg + z_t12_reap_comp + (1|id_house), data = df_sub_psfd_wide)
summaryh(mod_life_eval_t16)
mod_life_eval_t18 = lmer(z_t18_overall_life_eval ~ z_t12_supp_pos + z_t12_supp_neg + z_t12_reap_comp + (1|id_house), data = df_sub_psfd_wide)
summaryh(mod_life_eval_t18)
mod_life_eval_t20 = lmer(z_t20_overall_life_eval ~ z_t12_supp_pos + z_t12_supp_neg + z_t12_reap_comp + (1|id_house), data = df_sub_psfd_wide)
summaryh(mod_life_eval_t20)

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
mod_resid_life_eval_14 = lmer(z_t14_overall_life_eval ~ z_t12_supp_pos + z_t12_supp_neg + z_t12_reap_comp + z_t12_overall_life_eval + (1|id_house), data = df_sub_psfd_wide)
summaryh(mod_resid_life_eval_14)
mod_resid_life_eval_16 = lmer(z_t16_overall_life_eval ~ z_t12_supp_pos + z_t12_supp_neg + z_t12_reap_comp + z_t14_overall_life_eval + (1|id_house), data = df_sub_psfd_wide)
summaryh(mod_resid_life_eval_16)
mod_resid_life_eval_18 = lmer(z_t18_overall_life_eval ~ z_t12_supp_pos + z_t12_supp_neg + z_t12_reap_comp + z_t16_overall_life_eval + (1|id_house), data = df_sub_psfd_wide)
summaryh(mod_resid_life_eval_18)
mod_resid_life_eval_20 = lmer(z_t20_overall_life_eval ~ z_t12_supp_pos + z_t12_supp_neg + z_t12_reap_comp + z_t18_overall_life_eval + (1|id_house), data = df_sub_psfd_wide)
summaryh(mod_resid_life_eval_20)

### Residuals controlling for t1 -----
mod_resid_life_eval_14_12 = lmer(z_t14_overall_life_eval ~ z_t12_supp_pos + z_t12_supp_neg + z_t12_reap_comp + z_t12_overall_life_eval + (1|id_house), data = df_sub_psfd_wide)
summaryh(mod_resid_life_eval_14_12)
mod_resid_life_eval_16_12 = lmer(z_t16_overall_life_eval ~ z_t12_supp_pos + z_t12_supp_neg + z_t12_reap_comp + z_t12_overall_life_eval + (1|id_house), data = df_sub_psfd_wide)
summaryh(mod_resid_life_eval_16_12)
mod_resid_life_eval_18_12 = lmer(z_t18_overall_life_eval ~ z_t12_supp_pos + z_t12_supp_neg + z_t12_reap_comp + z_t12_overall_life_eval + (1|id_house), data = df_sub_psfd_wide)
summaryh(mod_resid_life_eval_18_12)
mod_resid_life_eval_20_12 = lmer(z_t20_overall_life_eval ~ z_t12_supp_pos + z_t12_supp_neg + z_t12_reap_comp + z_t12_overall_life_eval + (1|id_house), data = df_sub_psfd_wide)
summaryh(mod_resid_life_eval_20_12)

## Health -----
### Simple multiple regression -----
mod_health_t12 = lmer(z_t12_overall_health ~ z_t12_supp_pos + z_t12_supp_neg + z_t12_reap_comp + (1|id_house), data = df_sub_psfd_wide)
summaryh(mod_health_t12)
mod_health_t14 = lmer(z_t14_overall_health ~ z_t12_supp_pos + z_t12_supp_neg + z_t12_reap_comp + (1|id_house), data = df_sub_psfd_wide)
summaryh(mod_health_t14)
mod_health_t16 = lmer(z_t16_overall_health ~ z_t12_supp_pos + z_t12_supp_neg + z_t12_reap_comp + (1|id_house), data = df_sub_psfd_wide)
summaryh(mod_health_t16)
mod_health_t18 = lmer(z_t18_overall_health ~ z_t12_supp_pos + z_t12_supp_neg + z_t12_reap_comp + (1|id_house), data = df_sub_psfd_wide)
summaryh(mod_health_t18)
mod_health_t20 = lmer(z_t20_overall_health ~ z_t12_supp_pos + z_t12_supp_neg + z_t12_reap_comp + (1|id_house), data = df_sub_psfd_wide)
summaryh(mod_health_t20)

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
mod_resid_health_14 = lmer(z_t14_overall_health ~ z_t12_supp_pos + z_t12_supp_neg + z_t12_reap_comp + z_t12_overall_health + (1|id_house), data = df_sub_psfd_wide)
summaryh(mod_resid_health_14)
mod_resid_health_16 = lmer(z_t16_overall_health ~ z_t12_supp_pos + z_t12_supp_neg + z_t12_reap_comp + z_t14_overall_health + (1|id_house), data = df_sub_psfd_wide)
summaryh(mod_resid_health_16)
mod_resid_health_18 = lmer(z_t18_overall_health ~ z_t12_supp_pos + z_t12_supp_neg + z_t12_reap_comp + z_t16_overall_health + (1|id_house), data = df_sub_psfd_wide)
summaryh(mod_resid_health_18)
mod_resid_health_20 = lmer(z_t20_overall_health ~ z_t12_supp_pos + z_t12_supp_neg + z_t12_reap_comp + z_t18_overall_health + (1|id_house), data = df_sub_psfd_wide)
summaryh(mod_resid_health_20)

### Residuals controlling for t1 -----
mod_resid_health_14_12 = lmer(z_t14_overall_health ~ z_t12_supp_pos + z_t12_supp_neg + z_t12_reap_comp + z_t12_overall_health + (1|id_house), data = df_sub_psfd_wide)
summaryh(mod_resid_health_14_12)
mod_resid_health_16_12 = lmer(z_t16_overall_health ~ z_t12_supp_pos + z_t12_supp_neg + z_t12_reap_comp + z_t12_overall_health + (1|id_house), data = df_sub_psfd_wide)
summaryh(mod_resid_health_16_12)
mod_resid_health_18_12 = lmer(z_t18_overall_health ~ z_t12_supp_pos + z_t12_supp_neg + z_t12_reap_comp + z_t12_overall_health + (1|id_house), data = df_sub_psfd_wide)
summaryh(mod_resid_health_18_12)
mod_resid_health_20_12 = lmer(z_t20_overall_health ~ z_t12_supp_pos + z_t12_supp_neg + z_t12_reap_comp + z_t12_overall_health + (1|id_house), data = df_sub_psfd_wide)
summaryh(mod_resid_health_20_12)

## Emo_wb -----
### Simple multiple regression -----
mod_emo_wb_t12 = lmer(z_t12_emo_wb_comp ~ z_t12_supp_pos + z_t12_supp_neg + z_t12_reap_comp + (1|id_house), data = df_sub_psfd_wide)
summaryh(mod_emo_wb_t12)
mod_emo_wb_t16 = lmer(z_t16_emo_wb_comp ~ z_t12_supp_pos + z_t12_supp_neg + z_t12_reap_comp + (1|id_house), data = df_sub_psfd_wide)
summaryh(mod_emo_wb_t16)
mod_emo_wb_t20 = lmer(z_t20_emo_wb_comp ~ z_t12_supp_pos + z_t12_supp_neg + z_t12_reap_comp + (1|id_house), data = df_sub_psfd_wide)
summaryh(mod_emo_wb_t20)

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
mod_resid_emo_wb_16 = lmer(z_t16_emo_wb_comp ~ z_t12_supp_pos + z_t12_supp_neg + z_t12_reap_comp + z_t12_emo_wb_comp + (1|id_house), data = df_sub_psfd_wide)
summaryh(mod_resid_emo_wb_16)
mod_resid_emo_wb_20 = lmer(z_t20_emo_wb_comp ~ z_t12_supp_pos + z_t12_supp_neg + z_t12_reap_comp + z_t16_emo_wb_comp + (1|id_house), data = df_sub_psfd_wide)
summaryh(mod_resid_emo_wb_20)

### Residuals controlling for t1 -----
mod_resid_emo_wb_16_12 = lmer(z_t16_emo_wb_comp ~ z_t12_supp_pos + z_t12_supp_neg + z_t12_reap_comp + z_t12_emo_wb_comp + (1|id_house), data = df_sub_psfd_wide)
summaryh(mod_resid_emo_wb_16_12)
mod_resid_emo_wb_20_12 = lmer(z_t20_emo_wb_comp ~ z_t12_supp_pos + z_t12_supp_neg + z_t12_reap_comp + z_t12_emo_wb_comp + (1|id_house), data = df_sub_psfd_wide)
summaryh(mod_resid_emo_wb_20_12)

## Emotional Support -----
### Simple multiple regression -----
mod_emo_supp_t12 = lmer(z_t12_soc_emo_support_num ~ z_t12_supp_pos + z_t12_supp_neg + z_t12_reap_comp + (1|id_house), data = df_sub_psfd_wide)
summaryh(mod_emo_supp_t12)
mod_emo_supp_t18 = lmer(z_t18_soc_emo_support_num ~ z_t12_supp_pos + z_t12_supp_neg + z_t12_reap_comp + (1|id_house), data = df_sub_psfd_wide)
summaryh(mod_emo_supp_t18)

### Residuals -----
mod_resid_emo_supp_18 = lmer(z_t18_soc_emo_support_num ~ z_t12_supp_pos + z_t12_supp_neg + z_t12_reap_comp + z_t12_soc_emo_support_num + (1|id_house), data = df_sub_psfd_wide)
summaryh(mod_resid_emo_supp_18)
write_rds(mod_resid_emo_supp_18, "./analysis/sp5-stat_longti/out/mod_resid_emo_supp_18.rds")
#### Cov indcluded 
mod_resid_emo_supp_18_cov = lmer(z_t18_soc_emo_support_num ~ z_t12_supp_pos + z_t12_supp_neg + z_t12_reap_comp + z_t12_soc_emo_support_num + t12_gender + z_t12_age + z_t12_ses_salary_range + (1|id_house), data = df_sub_psfd_wide)
summaryh(mod_resid_emo_supp_18_cov)
#### Moderation 
mod_resid_emo_supp_18_gender = lmer(z_t18_soc_emo_support_num ~ z_t12_supp_pos*t12_gender + z_t12_supp_neg*t12_gender + z_t12_reap_comp*t12_gender + z_t12_soc_emo_support_num + (1|id_house), data = df_sub_psfd_wide)
summaryh(mod_resid_emo_supp_18_gender)
mod_resid_emo_supp_18_age = lmer(z_t18_soc_emo_support_num ~ z_t12_supp_pos*z_t12_age + z_t12_supp_neg*z_t12_age + z_t12_reap_comp*z_t12_age + z_t12_soc_emo_support_num + (1|id_house), data = df_sub_psfd_wide)
summaryh(mod_resid_emo_supp_18_age)
test(emtrends(mod_resid_emo_supp_18_age, ~z_t12_age, var = "z_t12_reap_comp", at = list(z_t12_age = c(-1, 0, 1)), pbkrtest.limit = 4000))

mod_resid_emo_supp_18_inc = lmer(z_t18_soc_emo_support_num ~ z_t12_supp_pos*z_t12_ses_salary_range + z_t12_supp_neg*z_t12_ses_salary_range + z_t12_reap_comp*z_t12_ses_salary_range + z_t12_soc_emo_support_num + (1|id_house), data = df_sub_psfd_wide)
summaryh(mod_resid_emo_supp_18_inc)


## Instrumental Support -----
### Simple multiple regression -----
mod_ins_supp_t12 = lmer(z_t12_soc_ins_support_num ~ z_t12_supp_pos + z_t12_supp_neg + z_t12_reap_comp + (1|id_house), data = df_sub_psfd_wide)
summaryh(mod_ins_supp_t12)
mod_ins_supp_t18 = lmer(z_t18_soc_ins_support_num ~ z_t12_supp_pos + z_t12_supp_neg + z_t12_reap_comp + (1|id_house), data = df_sub_psfd_wide)
summaryh(mod_ins_supp_t18)

### Residuals -----
mod_resid_ins_supp_18 = lmer(z_t18_soc_ins_support_num ~ z_t12_supp_pos + z_t12_supp_neg + z_t12_reap_comp + z_t12_soc_ins_support_num + (1|id_house), data = df_sub_psfd_wide)
summaryh(mod_resid_ins_supp_18)
write_rds(mod_resid_ins_supp_18, "./analysis/sp5-stat_longti/out/mod_resid_ins_supp_18.rds")
#### Cov indcluded
mod_resid_ins_supp_18_cov = lmer(z_t18_soc_ins_support_num ~ z_t12_supp_pos + z_t12_supp_neg + z_t12_reap_comp + z_t12_soc_ins_support_num + t12_gender + z_t12_age + z_t12_ses_salary_range + (1|id_house), data = df_sub_psfd_wide)
summaryh(mod_resid_ins_supp_18_cov)
#### Moderation
mod_resid_ins_supp_18_gender = lmer(z_t18_soc_ins_support_num ~ z_t12_supp_pos*t12_gender + z_t12_supp_neg*t12_gender + z_t12_reap_comp*t12_gender + z_t12_soc_ins_support_num + (1|id_house), data = df_sub_psfd_wide)
summaryh(mod_resid_ins_supp_18_gender)
mod_resid_ins_supp_18_age = lmer(z_t18_soc_ins_support_num ~ z_t12_supp_pos*z_t12_age + z_t12_supp_neg*z_t12_age + z_t12_reap_comp*z_t12_age + z_t12_soc_ins_support_num + (1|id_house), data = df_sub_psfd_wide)
summaryh(mod_resid_ins_supp_18_age)
mod_resid_ins_supp_18_inc = lmer(z_t18_soc_ins_support_num ~ z_t12_supp_pos*z_t12_ses_salary_range + z_t12_supp_neg*z_t12_ses_salary_range + z_t12_reap_comp*z_t12_ses_salary_range + z_t12_soc_ins_support_num + (1|id_house), data = df_sub_psfd_wide)
summaryh(mod_resid_ins_supp_18_inc)

# Desc stats -----

df_sub_psfd_2012 %>% summarise(mean_life_eval = mean(overall_life_eval, na.rm = T), sd_life_eval = sd(overall_life_eval, na.rm = T))
df_sub_psfd_2014 %>% summarise(mean_life_eval = mean(t14_overall_life_eval, na.rm = T), sd_life_eval = sd(t14_overall_life_eval, na.rm = T))
df_sub_psfd_2016 %>% summarise(mean_life_eval = mean(t16_overall_life_eval, na.rm = T), sd_life_eval = sd(t16_overall_life_eval, na.rm = T))
df_sub_psfd_2018 %>% summarise(mean_life_eval = mean(t18_overall_life_eval, na.rm = T), sd_life_eval = sd(t18_overall_life_eval, na.rm = T))
df_sub_psfd_2020 %>% summarise(mean_life_eval = mean(overall_life_eval, na.rm = T), sd_life_eval = sd(overall_life_eval, na.rm = T))

# Organize results (controlling for t1) --------
tab_model(mod_resid_life_eval_14_12, mod_resid_life_eval_16_12, mod_resid_life_eval_18_12, mod_resid_life_eval_20_12)
tab_model(mod_resid_health_14_12, mod_resid_health_16_12, mod_resid_health_18_12, mod_resid_health_20_12)
tab_model(mod_resid_emo_wb_16_12, mod_resid_emo_wb_20_12)
tab_model(mod_resid_emo_supp_18, mod_resid_ins_supp_18)

# Organize resid ----
tab_resid_life_eval = 
    huxreg(mod_resid_life_eval_14, mod_resid_life_eval_16, mod_resid_life_eval_18, mod_resid_life_eval_20,
       statistics = c(N = "nobs"), 
       ci_level = .95,
       omit_coefs = c("(Intercept)", "sd__(Intercept)","sd__Observation"),
       number_format = "%.2f")

index_prev_time = c(8,9)
tab_resid_life_eval$model2[index_prev_time] = tab_resid_life_eval$model2[index_prev_time + 2]
tab_resid_life_eval$model2[index_prev_time + 2] = c("", "")
tab_resid_life_eval$model3[index_prev_time] = tab_resid_life_eval$model3[index_prev_time + 4]
tab_resid_life_eval$model3[index_prev_time + 4] = c("", "")
tab_resid_life_eval$model4[index_prev_time] = tab_resid_life_eval$model4[index_prev_time + 6]
tab_resid_life_eval$model4[index_prev_time + 6] = c("", "")
tab_resid_life_eval = tab_resid_life_eval[-c(index_prev_time + 2, index_prev_time + 4, index_prev_time + 6),] 

tab_resid_life_eval[1, -1] = c("2014", "2016", "2018", "2020")
tab_resid_life_eval$names[2] = "Suppression of positive emotions (2012)"
tab_resid_life_eval$names[4] = "Suppression of negative emotions (2012)"
tab_resid_life_eval$names[6] = "Pro-hedonic reappraisal (2012)"
tab_resid_life_eval$names[8] = "Overall life evaluation at previous wave"

tab_resid_life_eval

tab_resid_life_eval %>% write_rds("./analysis/sp5-stat_longti/out/tab_resid_life_eval.rds")

tab_resid_health = 
    huxreg(mod_resid_health_14, mod_resid_health_16, mod_resid_health_18, mod_resid_health_20,
       statistics = c(N = "nobs"), 
       ci_level = .95,
       omit_coefs = c("(Intercept)", "sd__(Intercept)","sd__Observation"),
       number_format = "%.2f")

index_prev_time = c(8,9)
tab_resid_health$model2[index_prev_time] = tab_resid_health$model2[index_prev_time + 2]
tab_resid_health$model2[index_prev_time + 2] = c("", "")
tab_resid_health$model3[index_prev_time] = tab_resid_health$model3[index_prev_time + 4]
tab_resid_health$model3[index_prev_time + 4] = c("", "")
tab_resid_health$model4[index_prev_time] = tab_resid_health$model4[index_prev_time + 6]
tab_resid_health$model4[index_prev_time + 6] = c("", "")
tab_resid_health = tab_resid_health[-c(index_prev_time + 2, index_prev_time + 4, index_prev_time + 6),]

tab_resid_health[1, -1] = c("2014", "2016", "2018", "2020")
tab_resid_health$names[2] = "Suppression of positive emotions (2012)"
tab_resid_health$names[4] = "Suppression of negative emotions (2012)"
tab_resid_health$names[6] = "Pro-hedonic reappraisal (2012)"
tab_resid_health$names[8] = "Overall health at previous wave"

tab_resid_health

tab_resid_emo_wb = 
    huxreg(mod_resid_emo_wb_16, mod_resid_emo_wb_20,
       statistics = c(N = "nobs"), 
       ci_level = .95,
       omit_coefs = c("(Intercept)", "sd__(Intercept)","sd__Observation"),
       number_format = "%.2f")

index_prev_time = c(8,9)
tab_resid_emo_wb$model2[index_prev_time] = tab_resid_emo_wb$model2[index_prev_time + 2]
tab_resid_emo_wb$model2[index_prev_time + 2] = c("", "")
tab_resid_emo_wb = tab_resid_emo_wb[-c(index_prev_time + 2),]

tab_resid_emo_wb[1, -1] = c("2016", "2020")
tab_resid_emo_wb$names[2] = "Suppression of positive emotions (2012)"
tab_resid_emo_wb$names[4] = "Suppression of negative emotions (2012)"
tab_resid_emo_wb$names[6] = "Pro-hedonic reappraisal (2012)"
tab_resid_emo_wb$names[8] = "Emotional well-being at previous wave"

tab_resid_emo_wb

# Plot ----
mod_resid_emo_wb_16 %>% summary

df_effect_plt = 
    bind_rows(
        bind_rows(
        tidy(mod_resid_life_eval_14, conf.int = T) %>% mutate(wave = "2014"),
        tidy(mod_resid_life_eval_16, conf.int = T) %>% mutate(wave = "2016"),
        tidy(mod_resid_life_eval_18, conf.int = T) %>% mutate(wave = "2018"),
        ) %>% mutate(dv = "Life evaluation (cognitive WB)"), 
        bind_rows(
        tidy(mod_resid_health_14, conf.int = T) %>% mutate(wave = "2014"),
        tidy(mod_resid_health_16, conf.int = T) %>% mutate(wave = "2016"),
        tidy(mod_resid_health_18, conf.int = T) %>% mutate(wave = "2018"),
        ) %>% mutate(dv = "Physical Health"), 
        bind_rows(
        tidy(mod_resid_emo_wb_16, conf.int = T) %>% mutate(wave = "2016"),
        tidy(mod_resid_emo_wb_20, conf.int = T) %>% mutate(wave = "2020"),
        ) %>% mutate(dv = "Affective WB"), 
        bind_rows(
        tidy(mod_resid_emo_supp_18, conf.int = T) %>% mutate(wave = "2018"),
        ) %>% mutate(dv = "Social WB (emotional support)"),
        bind_rows(
        tidy(mod_resid_ins_supp_18, conf.int = T) %>% mutate(wave = "2018"),
        ) %>% mutate(dv = "Social WB (instrumental support)"
        )
    ) %>% filter(str_detect(term, "z_t12_supp_pos|z_t12_supp_neg|z_t12_reap_comp")) 

df_effect_plt %>% 
    ggplot(aes(x = term, y = estimate, ymin = conf.low, ymax = conf.high, color = wave)) +
    geom_pointrange(position = position_dodge(width = .5), aes(shape = dv)) +
    geom_hline(yintercept = 0, linetype = "dashed") +
    theme_minimal() +
    theme(legend.position = "bottom") +
    labs(x = "", y = "Effect size", fill = "Wave") +
    scale_color_manual(values = c("2014" = "red", "2016" = "blue", "2018" = "green")) +
    coord_flip()


plt_resid_life_eval =
    bind_rows(
        tidy(mod_resid_life_eval_14, conf.int = T) %>% mutate(wave = str_c("2014 (n = ", nobs(mod_resid_life_eval_14), ")")),
        tidy(mod_resid_life_eval_16, conf.int = T) %>% mutate(wave = str_c("2016 (n = ", nobs(mod_resid_life_eval_16), ")")),
        tidy(mod_resid_life_eval_18, conf.int = T) %>% mutate(wave = str_c("2018 (n = ", nobs(mod_resid_life_eval_18), ")")),
        tidy(mod_resid_life_eval_20, conf.int = T) %>% mutate(wave = str_c("2018 (n = ", nobs(mod_resid_life_eval_20), ")")),
        ) %>% mutate(dv = "Life evaluation (cognitive WB)") %>% 
    filter(str_detect(term, "z_t12_supp_pos|z_t12_supp_neg|z_t12_reap_comp")) %>% 
    mutate(term = factor(term, levels = c("z_t12_reap_comp", "z_t12_supp_pos", "z_t12_supp_neg"))) %>%
    ggplot(aes(x=term, y=estimate, fill=wave)) + 
    geom_bar(stat="identity", color="black", position=position_dodge()) + 
    geom_errorbar(aes(ymin=conf.low, ymax=conf.high), width=.1, position=position_dodge(.9)) + 
    theme_minimal() + 
    xlab("") + ylab("β") + 
    theme(
        axis.title = element_text(size = 20),
        axis.text.y = element_text(size = 16), 
        axis.text.x = element_text(size = 20),
        legend.text = element_text(size = 18),
    ) + 
    scale_x_discrete(labels=c("Pro-hedonic reappraisal at 2012", "Suppression of positive emotions 2012", "Suppression of negative emotions 2012")) +
    scale_y_continuous(breaks = seq(-.10, .15, .05), limits = c(-.1, .15)) +
    ggsci::scale_fill_jama(name = " ") 

plt_resid_life_eval

plt_resid_health = 
    bind_rows(
        tidy(mod_resid_health_14, conf.int = T) %>% mutate(wave = str_c("2014 (n = ", nobs(mod_resid_health_14), ")")),
        tidy(mod_resid_health_16, conf.int = T) %>% mutate(wave = str_c("2016 (n = ", nobs(mod_resid_health_16), ")")),
        tidy(mod_resid_health_18, conf.int = T) %>% mutate(wave = str_c("2018 (n = ", nobs(mod_resid_health_18), ")")),
        tidy(mod_resid_health_20, conf.int = T) %>% mutate(wave = str_c("2018 (n = ", nobs(mod_resid_health_20), ")")),
        ) %>% mutate(dv = "Physical Health") %>% 
    filter(str_detect(term, "z_t12_supp_pos|z_t12_supp_neg|z_t12_reap_comp")) %>% 
    mutate(term = factor(term, levels = c("z_t12_reap_comp", "z_t12_supp_pos", "z_t12_supp_neg"))) %>%
    ggplot(aes(x=term, y=estimate, fill=wave)) + 
    geom_bar(stat="identity", color="black", position=position_dodge()) + 
    geom_errorbar(aes(ymin=conf.low, ymax=conf.high), width=.1, position=position_dodge(.9)) + 
    theme_minimal() + 
    xlab("") + ylab("β") + 
    theme(
        axis.title = element_text(size = 20),
        axis.text.y = element_text(size = 16), 
        axis.text.x = element_text(size = 20),
        legend.text = element_text(size = 18),
    ) + 
    scale_x_discrete(labels=c("Pro-hedonic reappraisal at 2012", "Suppression of positive emotions 2012", "Suppression of negative emotions 2012")) +
    scale_y_continuous(breaks = seq(-.10, .15, .05), limits = c(-.1, .15)) +
    ggsci::scale_fill_jama(name = " ")

plt_resid_health

plt_resid_emo_wb = 
    bind_rows(
        tidy(mod_resid_emo_wb_16, conf.int = T) %>% mutate(wave = str_c("2016 (n = ", nobs(mod_resid_emo_wb_16), ")")),
        tidy(mod_resid_emo_wb_20, conf.int = T) %>% mutate(wave = str_c("2020 (n = ", nobs(mod_resid_emo_wb_20), ")")),
        ) %>% mutate(dv = "Affective WB") %>% 
    filter(str_detect(term, "z_t12_supp_pos|z_t12_supp_neg|z_t12_reap_comp")) %>% 
    mutate(term = factor(term, levels = c("z_t12_reap_comp", "z_t12_supp_pos", "z_t12_supp_neg"))) %>%
    ggplot(aes(x=term, y=estimate, fill=wave)) + 
    geom_bar(stat="identity", color="black", position=position_dodge()) + 
    geom_errorbar(aes(ymin=conf.low, ymax=conf.high), width=.1, position=position_dodge(.9)) + 
    theme_minimal() + 
    xlab("") + ylab("β") + 
    theme(
        axis.title = element_text(size = 20),
        axis.text.y = element_text(size = 16), 
        axis.text.x = element_text(size = 20),
        legend.text = element_text(size = 18),
    ) + 
    scale_x_discrete(labels=c("Pro-hedonic reappraisal at 2012", "Suppression of positive emotions 2012", "Suppression of negative emotions 2012")) +
    scale_y_continuous(breaks = seq(-.10, .15, .05), limits = c(-.1, .15)) +
    scale_fill_manual(name = " ", values = pal_jama("default")(4)[c(2, 4)])

plt_resid_emo_wb

plt_resid_support = 
    bind_rows(
    tidy(mod_resid_emo_supp_18, conf.int = T) %>% mutate(wave = str_c("2018 (n = ", nobs(mod_resid_emo_supp_18), ")")) %>% mutate(dv = "Social WB (emotional support)") , 
    tidy(mod_resid_ins_supp_18, conf.int = T) %>% mutate(wave = str_c("2018 (n = ", nobs(mod_resid_ins_supp_18), ")")) %>% mutate(dv = "Social WB (instrumental support)")
    ) %>% 
    filter(str_detect(term, "z_t12_supp_pos|z_t12_supp_neg|z_t12_reap_comp")) %>% 
    mutate(term = factor(term, levels = c("z_t12_reap_comp", "z_t12_supp_pos", "z_t12_supp_neg"))) %>%
    ggplot(aes(x=term, y=estimate, fill=wave)) +
    geom_bar(stat="identity", color="black", position=position_dodge()) +
    geom_errorbar(aes(ymin=conf.low, ymax=conf.high), width=.1, position=position_dodge(.9)) +
    theme_minimal() +
    xlab("") + ylab("β") +
    theme(
        axis.title = element_text(size = 20),
        axis.text.y = element_text(size = 16), 
        axis.text.x = element_text(size = 20),
        legend.text = element_text(size = 18),
    ) + 
    scale_x_discrete(labels=c("Pro-hedonic reappraisal at 2012", "Suppression of positive emotions 2012", "Suppression of negative emotions 2012")) +
    scale_y_continuous(breaks = seq(-.15, .15, .05), limits = c(-.18, .15)) +
    scale_fill_manual(name = " ", values = pal_jama("default")(4)[c(3, 3)]) + 
    facet_wrap(~dv)

plt_resid_support


# Effect tree -----
df_plt_all = 
    bind_rows(
        bind_rows(
        tidy(mod_life_eval_t14, conf.int = T) %>% mutate(wave = "2014", wave_n = str_c("2014 (n = ", nobs(mod_life_eval_t14), ")")),
        tidy(mod_life_eval_t16, conf.int = T) %>% mutate(wave = "2016", wave_n = str_c("2016 (n = ", nobs(mod_life_eval_t16), ")")),
        tidy(mod_life_eval_t18, conf.int = T) %>% mutate(wave = "2018", wave_n = str_c("2018 (n = ", nobs(mod_life_eval_t18), ")")),
        tidy(mod_life_eval_t20, conf.int = T) %>% mutate(wave = "2020", wave_n = str_c("2020 (n = ", nobs(mod_life_eval_t20), ")")),
        ) %>% mutate(dv = "Life evaluation (cognitive WB)"),
        bind_rows(
        tidy(mod_health_t14, conf.int = T) %>% mutate(wave = "2014", wave_n = str_c("2014 (n = ", nobs(mod_health_t14), ")")),
        tidy(mod_health_t16, conf.int = T) %>% mutate(wave = "2016", wave_n = str_c("2016 (n = ", nobs(mod_health_t16), ")")),
        tidy(mod_health_t18, conf.int = T) %>% mutate(wave = "2018", wave_n = str_c("2018 (n = ", nobs(mod_health_t18), ")")),
        tidy(mod_health_t20, conf.int = T) %>% mutate(wave = "2020", wave_n = str_c("2020 (n = ", nobs(mod_health_t20), ")")),
        ) %>% mutate(dv = "Physical Health"),
        bind_rows(
        tidy(mod_emo_wb_t16, conf.int = T) %>% mutate(wave = "2016", wave_n = str_c("2016 (n = ", nobs(mod_emo_wb_t16), ")")),
        tidy(mod_emo_wb_t20, conf.int = T) %>% mutate(wave = "2020", wave_n = str_c("2020 (n = ", nobs(mod_emo_wb_t20), ")")),
        ) %>% mutate(dv = "Affective WB"),
        bind_rows(
        tidy(mod_emo_supp_t18, conf.int = T) %>% mutate(wave = "2018", wave_n = str_c("2018 (n = ", nobs(mod_emo_supp_t18), ")")) %>% mutate(dv = "Social WB (emotional support)"),
        tidy(mod_ins_supp_t18, conf.int = T) %>% mutate(wave = "2018", wave_n = str_c("2018 (n = ", nobs(mod_ins_supp_t18), ")")) %>% mutate(dv = "Social WB (instrumental support)"))
    ) %>% 
    filter(str_detect(term, "z_t12_supp_pos|z_t12_supp_neg|z_t12_reap_comp")) %>%
    mutate(term = factor(term, levels = c("z_t12_reap_comp", "z_t12_supp_pos", "z_t12_supp_neg"))) %>% 
    mutate(dv = factor(dv, levels = c("Life evaluation (cognitive WB)", "Physical Health", "Affective WB", "Social WB (emotional support)", "Social WB (instrumental support)"))) 

plt_all = 
    df_plt_all %>%
    ggplot(aes(x=wave, y=estimate, color=term, shape = dv)) + 
    geom_hline(yintercept = 0, color = "gray20", linetype = "dashed") +
    geom_hline(yintercept = seq(-.20, .20, .05), color = "gray90", alpha = .8) +
    geom_vline(xintercept = c(1.5, 2.5, 3.5), color = "gray70", linetype = "longdash") +
    geom_pointrange(aes(ymin=conf.low, ymax=conf.high), position=position_dodge(width = .8), size = 1.2, fatten = 5, linewidth = 1.2) +
    theme_blank() +
    xlab("") + ylab(TeX("$\\beta$")) +
    theme(
        axis.title = element_text(size = 22, color = "black"),
        axis.text.y = element_text(size = 18, color = "black"), 
        axis.text.x = element_text(size = 20, face = "bold", color = "black"),
        legend.text = element_text(size = 18),
        legend.title = element_text(size = 18, face = "bold"),
        legend.position = "top", legend.box = "vertical"
    ) +
    scale_fill_manual(name = " ", values = pal_jama("default")(3)) +
    scale_y_continuous(breaks = seq(-.20, .20, .05), limits = c(-.20, .20), labels = function(x) round(x, 2) %>% as.character()) + 
    scale_x_discrete(position = "top") +
    scale_color_manual(name = "ER measured at 2012", values = c("#DF8F44FF", "#7601bee7", "#80796BFF"), labels=c("Pro-hedonic reappraisal", "Suppression of positive emotions", "Suppression of negative emotions")) + 
    labs(shape = "WB indicies") + 
    guides(color = guide_legend(order = 1), shape = guide_legend(order = 2))
plt_all
ggsave(plt_all, filename = "./SAS_2025/plt_all.pdf", width = 23, height = 14, dpi = 1200)


df_plt_resid_all = 
    bind_rows(
    bind_rows(
        tidy(mod_resid_life_eval_14, conf.int = T) %>% mutate(wave = "2014", wave_n = str_c("2014 (n = ", nobs(mod_resid_life_eval_14), ")")),
        tidy(mod_resid_life_eval_16, conf.int = T) %>% mutate(wave = "2016", wave_n = str_c("2016 (n = ", nobs(mod_resid_life_eval_16), ")")),
        tidy(mod_resid_life_eval_18, conf.int = T) %>% mutate(wave = "2018", wave_n = str_c("2018 (n = ", nobs(mod_resid_life_eval_18), ")")),
        tidy(mod_resid_life_eval_20, conf.int = T) %>% mutate(wave = "2020", wave_n = str_c("2020 (n = ", nobs(mod_resid_life_eval_20), ")")),
        ) %>% mutate(dv = "Life evaluation (cognitive WB)"), 
    bind_rows(
        tidy(mod_resid_health_14, conf.int = T) %>% mutate(wave = "2014", wave_n = str_c("2014 (n = ", nobs(mod_resid_health_14), ")")),
        tidy(mod_resid_health_16, conf.int = T) %>% mutate(wave = "2016", wave_n = str_c("2016 (n = ", nobs(mod_resid_health_16), ")")),
        tidy(mod_resid_health_18, conf.int = T) %>% mutate(wave = "2018", wave_n = str_c("2018 (n = ", nobs(mod_resid_health_18), ")")),
        tidy(mod_resid_health_20, conf.int = T) %>% mutate(wave = "2020", wave_n = str_c("2020 (n = ", nobs(mod_resid_health_20), ")")),
        ) %>% mutate(dv = "Physical Health"), 
    bind_rows(
        tidy(mod_resid_emo_wb_16, conf.int = T) %>% mutate(wave = "2016", wave_n = str_c("2016 (n = ", nobs(mod_resid_emo_wb_16), ")")),
        tidy(mod_resid_emo_wb_20, conf.int = T) %>% mutate(wave = "2020", wave_n = str_c("2020 (n = ", nobs(mod_resid_emo_wb_20), ")")),
        ) %>% mutate(dv = "Affective WB"),
    bind_rows(
        tidy(mod_resid_emo_supp_18, conf.int = T) %>% mutate(wave = "2018", wave_n = str_c("2018 (n = ", nobs(mod_resid_emo_supp_18), ")")) %>% mutate(dv = "Social WB (emotional support)"),
        tidy(mod_resid_ins_supp_18, conf.int = T) %>% mutate(wave = "2018", wave_n = str_c("2018 (n = ", nobs(mod_resid_ins_supp_18), ")")) %>% mutate(dv = "Social WB (instrumental support)")
        )
    ) %>% 
    filter(str_detect(term, "z_t12_supp_pos|z_t12_supp_neg|z_t12_reap_comp")) %>% 
    mutate(term = factor(term, levels = c("z_t12_reap_comp", "z_t12_supp_pos", "z_t12_supp_neg"))) %>% 
    mutate(dv = factor(dv, levels = c("Life evaluation (cognitive WB)", "Physical Health", "Affective WB", "Social WB (emotional support)", "Social WB (instrumental support)"))) 

plt_resid_all = 
    df_plt_resid_all %>%
    ggplot(aes(x=wave, y=estimate, color=term, shape = dv)) + 
    geom_hline(yintercept = 0, color = "gray70", linetype = "dashed") +
    geom_hline(yintercept = seq(-.2, .2, .05), color = "gray90", alpha = .8) +
    geom_vline(xintercept = c(1.5, 2.5, 3.5), color = "gray70", linetype = "longdash") +
    geom_pointrange(aes(ymin=conf.low, ymax=conf.high), position=position_dodge(width = .8), size = 1.2, fatten = 5, linewidth = 1.2) +
    theme_blank() +
    xlab("") + ylab(TeX("$\\beta$")) +
    theme(
        axis.title = element_text(size = 22, color = "black"),
        axis.text.y = element_text(size = 18, color = "black"), 
        axis.text.x = element_text(size = 20, face = "bold", color = "black"),
        legend.text = element_text(size = 18),
        legend.title = element_text(size = 18, face = "bold"),
        legend.position = "top", legend.box = "vertical"
    ) +
    scale_fill_manual(name = " ", values = pal_jama("default")(3)) +
    scale_y_continuous(breaks = seq(-.2, .2, .05), limits = c(-.2, .2), labels = function(x) round(x, 2) %>% as.character()) + 
    scale_x_discrete(position = "top", labels = c("2014 (controlled for DV at t-1)", "2016 (controlled for DV at t-1)", "2018 (controlled for DV at t-1)", "2020 (controlled for DV at t-1)")) +
    scale_color_manual(name = "ER measured at 2012", values = c("#DF8F44FF", "#7601bee7", "#80796BFF"), labels=c("Pro-hedonic reappraisal", "Suppression of positive emotions", "Suppression of negative emotions")) + 
    labs(shape = "WB indicies") + 
    guides(color = guide_legend(order = 1), shape = guide_legend(order = 2))
plt_resid_all

ggsave(plt_resid_all, filename = "./SAS_2025/plt_resid_all.pdf", width = 23, height = 14, dpi = 1200)

plt_combine = ggpubr::ggarrange(plt_all, plt_resid_all, ncol = 1, nrow = 2, common.legend = T, legend = "bottom")
ggsave(plt_combine, filename = "./SAS_2025/plt_combine.pdf", width = 23, height = 14, dpi = 1200)
